/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Sends the values to an InfluxDB server. Its address is in the settings:
 *
 *   influx/url    where to write, "{token}" in it stands for the token
 *   influx/token  sent in the Authorization header, if it is not in the URL
 *
 * Telegrams stay in the queue until the server has confirmed them. If the answer
 * gets lost, they are sent again with the same time. That does no harm, InfluxDB
 * overwrites values that have the same name and time.
 */

#include <ctype.h>
#include <errno.h>
#include <string.h>

#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/http/client.h>
#include <zephyr/net/http/parser_url.h>
#include <zephyr/net/socket.h>
#include <zephyr/settings/settings.h>
#include <zephyr/shell/shell.h>

#include "clock.h"
#include "ebus.h"
#include "influx.h"
#include "queue.h"

LOG_MODULE_REGISTER(ebus_influx, LOG_LEVEL_INF);

#define URL_KEY   "influx/url"
#define TOKEN_KEY "influx/token"

#define TOKEN_PLACEHOLDER "{token}"

/* The shell takes no longer lines */
#define VALUE_MAX CONFIG_SHELL_CMD_BUFF_SIZE

/* Doubled after each error */
#define SEND_INTERVAL_S 10
#define RETRY_MAX_S     60

#define ANSWER_TIMEOUT_MS 10000

/* Between two requests, when there is more to send than fits into one */
#define PAUSE K_MSEC(500)

enum sender_state {
	STATE_STARTING,
	STATE_NO_URL,
	STATE_NO_TOKEN,
	STATE_BAD_SETTINGS,
	STATE_NO_TIME,
	STATE_NO_ADDRESS,
	STATE_NO_CONNECTION,
	STATE_NO_ANSWER,
	/* code is the HTTP status */
	STATE_REFUSED,
	STATE_WORKING,
};

static struct {
	enum sender_state state;
	int code;
	uint32_t sent;
	uint32_t rejected;
	int64_t last_sent;
} status;

static K_MUTEX_DEFINE(status_lock);

/* Given when the settings have changed */
static K_SEM_DEFINE(wake, 0, 1);

static K_THREAD_STACK_DEFINE(influx_stack, 6144);
static struct k_thread influx_thread;

/* Reads a setting as text. Returns its length, 0 if it is not set. */
static int load(const char *key, char *text, size_t size)
{
	ssize_t len = settings_load_one(key, text, size - 1);

	if (len < 0) {
		text[0] = '\0';
		return len == -ENOENT ? 0 : len;
	}

	len = MIN(len, size - 1);
	text[len] = '\0';

	return len;
}

/* Returns what is wrong with the URL, or NULL */
static const char *check_url(const char *url)
{
	struct http_parser_url parts;

	http_parser_url_init(&parts);

	if (strncmp(url, "http://", strlen("http://")) != 0) {
		return "the URL has to start with http://, https is not supported";
	}

	if (http_parser_parse_url(url, strlen(url), 0, &parts) != 0) {
		return "not a valid URL";
	}

	/* it would be visible in "ebus influx status" */
	if ((parts.field_set & BIT(UF_USERINFO)) != 0) {
		return "no user and password in the URL, use \"ebus influx token\"";
	}

	if ((parts.field_set & BIT(UF_FRAGMENT)) != 0) {
		return "no # in the URL";
	}

	if ((parts.field_set & BIT(UF_PATH)) == 0) {
		return "the URL has no path, for example /write?db=<database>";
	}

	if (strstr(url, "precision=") != NULL) {
		return "no precision in the URL, the times are in nanoseconds";
	}

	return NULL;
}

/* The token becomes part of an HTTP header or of the URL */
static bool token_valid(const char *token)
{
	for (const char *c = token; *c != '\0'; c++) {
		if (*c <= ' ' || *c > '~') {
			return false;
		}
	}

	return token[0] != '\0';
}

static void format_state(enum sender_state state, int code, char *text, size_t size)
{
	static const char *const texts[] = {
		[STATE_STARTING] = "starting",
		[STATE_NO_URL] = "off, there is no URL",
		[STATE_NO_TOKEN] = "the URL needs a token, but there is none",
		[STATE_BAD_SETTINGS] = "URL or token not usable",
		[STATE_NO_TIME] = "waiting for the time",
		[STATE_NO_ADDRESS] = "server name not found",
		[STATE_NO_CONNECTION] = "no connection to the server",
		[STATE_NO_ANSWER] = "no answer from the server",
		[STATE_REFUSED] = "the server answered with HTTP status",
		[STATE_WORKING] = "working",
	};

	if (code != 0) {
		snprintk(text, size, "%s %d", texts[state], code);
	} else {
		snprintk(text, size, "%s", texts[state]);
	}
}

/* Only logs changes, not each attempt */
static void set_state(enum sender_state state, int code)
{
	char text[64];
	bool changed;

	k_mutex_lock(&status_lock, K_FOREVER);
	changed = status.state != state || status.code != code;
	status.state = state;
	status.code = code;
	k_mutex_unlock(&status_lock);

	if (!changed) {
		return;
	}

	format_state(state, code, text, sizeof(text));
	if (state == STATE_WORKING || state == STATE_NO_URL || state == STATE_NO_TIME ||
	    state == STATE_STARTING) {
		LOG_INF("%s", text);
	} else {
		LOG_WRN("%s", text);
	}
}

/* What is needed for a request, only used by the sender thread */
static struct {
	char host[VALUE_MAX];
	/* the same in brackets if it is an IPv6 address */
	char host_header[VALUE_MAX];
	char port[6];
	/* path and query, with the token in it if it belongs there */
	char path[2 * VALUE_MAX];
	/* empty if the token is in the path or there is none */
	char authorization[VALUE_MAX + 32];
} server;

/* Appends the token to the path, percent-encoded where necessary */
static bool append_token(const char *token, size_t *len)
{
	for (const char *c = token; *c != '\0'; c++) {
		bool plain = isalnum((unsigned char)*c) != 0 || strchr("-._~", *c) != NULL;

		if (*len + 4 > sizeof(server.path)) {
			return false;
		}
		*len += snprintk(&server.path[*len], 4, plain ? "%c" : "%%%02X", *c);
	}

	return true;
}

static bool build_path(const char *path, const char *token)
{
	size_t len = 0;

	while (*path != '\0') {
		if (strncmp(path, TOKEN_PLACEHOLDER, strlen(TOKEN_PLACEHOLDER)) == 0) {
			if (!append_token(token, &len)) {
				return false;
			}
			path += strlen(TOKEN_PLACEHOLDER);
			continue;
		}
		if (len + 1 >= sizeof(server.path)) {
			return false;
		}
		server.path[len++] = *path++;
	}
	server.path[len] = '\0';

	return true;
}

/* Fills in server from the settings */
static bool load_server(void)
{
	static char url[VALUE_MAX];
	static char token[VALUE_MAX];
	struct http_parser_url parts;
	bool in_url;
	int url_len = load(URL_KEY, url, sizeof(url));
	int token_len = load(TOKEN_KEY, token, sizeof(token));

	if (url_len == 0) {
		set_state(STATE_NO_URL, 0);
		return false;
	}

	/* "settings write" can store anything */
	if (url_len < 0 || token_len < 0 || check_url(url) != NULL ||
	    (token_len > 0 && !token_valid(token))) {
		set_state(STATE_BAD_SETTINGS, 0);
		return false;
	}

	in_url = strstr(url, TOKEN_PLACEHOLDER) != NULL;
	if (in_url && token_len == 0) {
		set_state(STATE_NO_TOKEN, 0);
		return false;
	}

	http_parser_url_init(&parts);
	(void)http_parser_parse_url(url, url_len, 0, &parts);

	snprintk(server.host, sizeof(server.host), "%.*s", parts.field_data[UF_HOST].len,
		 &url[parts.field_data[UF_HOST].off]);
	snprintk(server.host_header, sizeof(server.host_header),
		 strchr(server.host, ':') != NULL ? "[%s]" : "%s", server.host);
	snprintk(server.port, sizeof(server.port), "%u",
		 (parts.field_set & BIT(UF_PORT)) != 0 ? parts.port : 80);

	server.authorization[0] = '\0';
	if (token_len > 0 && !in_url) {
		snprintk(server.authorization, sizeof(server.authorization),
			 "Authorization: Token %s\r\n", token);
	}

	if (!build_path(&url[parts.field_data[UF_PATH].off], token)) {
		set_state(STATE_BAD_SETTINGS, 0);
		return false;
	}

	/* The settings are fine now. Other errors stay until something has been sent. */
	if (status.state == STATE_NO_URL || status.state == STATE_NO_TOKEN ||
	    status.state == STATE_BAD_SETTINGS) {
		set_state(STATE_STARTING, 0);
	}

	return true;
}

/* Returns a socket, or -1 */
static int connect_server(void)
{
	const struct zsock_addrinfo hints = {
		.ai_family = NET_AF_INET6,
		.ai_socktype = NET_SOCK_STREAM,
	};
	const struct zsock_timeval timeout = {.tv_sec = ANSWER_TIMEOUT_MS / MSEC_PER_SEC};
	struct zsock_addrinfo *addresses;
	int sock = -1;
	int error = 0;

	if (zsock_getaddrinfo(server.host, server.port, &hints, &addresses) != 0) {
		set_state(STATE_NO_ADDRESS, 0);
		return -1;
	}

	for (const struct zsock_addrinfo *address = addresses; address != NULL;
	     address = address->ai_next) {
		sock = zsock_socket(address->ai_family, address->ai_socktype, address->ai_protocol);
		if (sock < 0) {
			error = -errno;
			break;
		}

		/* otherwise sending could wait forever */
		(void)zsock_setsockopt(sock, ZSOCK_SOL_SOCKET, ZSOCK_SO_SNDTIMEO, &timeout,
				       sizeof(timeout));

		if (zsock_connect(sock, address->ai_addr, address->ai_addrlen) == 0) {
			break;
		}

		error = -errno;
		zsock_close(sock);
		sock = -1;
	}
	zsock_freeaddrinfo(addresses);

	if (sock < 0) {
		set_state(STATE_NO_CONNECTION, error);
	}

	return sock;
}

static int on_response(struct http_response *response, enum http_final_call final, void *user_data)
{
	int *http_status = user_data;

	ARG_UNUSED(final);

	*http_status = response->http_status_code;

	return 0;
}

/* Returns the HTTP status, or 0 if there was no complete answer */
static int post(const char *body, size_t len)
{
	static struct http_request request;
	static uint8_t answer[256];
	/* No "Connection: close": InfluxDB would then refuse a wrong token without
	 * reading the values, and the answer would get lost.
	 */
	const char *const headers[] = {
		server.authorization[0] != '\0' ? server.authorization : NULL,
		NULL,
	};
	int http_status = 0;
	int sock;
	int ret;

	sock = connect_server();
	if (sock < 0) {
		return 0;
	}

	request = (struct http_request){
		.method = HTTP_POST,
		.url = server.path,
		.protocol = "HTTP/1.1",
		.host = server.host_header,
		.port = server.port,
		.header_fields = headers,
		.content_type_value = "text/plain; charset=utf-8",
		.payload = body,
		.payload_len = len,
		.response = on_response,
		.recv_buf = answer,
		.recv_buf_len = sizeof(answer),
	};

	ret = http_client_req(sock, &request, ANSWER_TIMEOUT_MS, &http_status);
	zsock_close(sock);

	/* on_response() is also called for a part of the answer. If the rest is missing,
	 * the status does not count.
	 */
	if (ret < 0 || http_status == 0) {
		set_state(STATE_NO_ANSWER, MIN(ret, 0));
		return 0;
	}

	return http_status;
}

enum result {
	RESULT_DONE,
	RESULT_MORE,
	RESULT_FAILED,
};

/* Sends as many telegrams as fit into one request */
static enum result send_batch(void)
{
	static char body[4096];
	static struct queue_entry entry;
	uint32_t pos = queue_start();
	uint32_t telegrams = 0;
	size_t len = 0;
	bool more = false;
	int http_status;
	bool ok;

	while (true) {
		uint32_t next = pos;
		int64_t time;
		int ret;

		if (!queue_read(&next, &entry)) {
			break;
		}

		time = entry.time;
		if (entry.is_uptime && !clock_from_uptime(entry.time, &time)) {
			set_state(STATE_NO_TIME, 0);
			return RESULT_FAILED;
		}

		ret = ebus_influx_lines(entry.data, entry.len, (uint64_t)time * NSEC_PER_MSEC,
					&body[len], sizeof(body) - len);
		if (ret == EBUS_NO_SPACE && len > 0) {
			more = true;
			break;
		}

		if (ret > 0) {
			len += ret;
			telegrams++;
		}
		pos = next;
	}

	if (len == 0) {
		queue_remove(pos);
		return RESULT_DONE;
	}

	/* Without the last line break: influxdb-guard fails on the empty line after it */
	http_status = post(body, len - 1);
	if (http_status == 0) {
		return RESULT_FAILED;
	}

	ok = http_status >= 200 && http_status < 300;

	/* The server does not like the data and will not like it next time */
	if (http_status == 400 || http_status == 413 || http_status == 422) {
		LOG_WRN("the server rejected %u telegrams", telegrams);
	} else if (!ok) {
		set_state(STATE_REFUSED, http_status);
		return RESULT_FAILED;
	}

	queue_remove(pos);

	k_mutex_lock(&status_lock, K_FOREVER);
	if (ok) {
		status.sent += telegrams;
		status.last_sent = k_uptime_get();
	} else {
		status.rejected += telegrams;
	}
	k_mutex_unlock(&status_lock);

	set_state(ok ? STATE_WORKING : STATE_REFUSED, ok ? 0 : http_status);

	return more ? RESULT_MORE : RESULT_DONE;
}

static void influx_thread_main(void *p1, void *p2, void *p3)
{
	int interval = SEND_INTERVAL_S;

	ARG_UNUSED(p1);
	ARG_UNUSED(p2);
	ARG_UNUSED(p3);

	while (true) {
		enum result result = RESULT_FAILED;

		if (k_sem_take(&wake, K_SECONDS(interval)) == 0) {
			interval = SEND_INTERVAL_S;
		}

		while (load_server()) {
			result = send_batch();
			if (result != RESULT_MORE) {
				break;
			}
			k_sleep(PAUSE);
		}

		if (status.state == STATE_NO_URL) {
			queue_clear();
			interval = SEND_INTERVAL_S;
		} else if (result == RESULT_FAILED && status.state != STATE_NO_TIME) {
			interval = MIN(interval * 2, RETRY_MAX_S);
		} else {
			interval = SEND_INTERVAL_S;
		}
	}
}

void influx_start(void)
{
	k_thread_create(&influx_thread, influx_stack, K_THREAD_STACK_SIZEOF(influx_stack),
			influx_thread_main, NULL, NULL, NULL, K_LOWEST_APPLICATION_THREAD_PRIO, 0,
			K_NO_WAIT);
	k_thread_name_set(&influx_thread, "ebus_influx");
}

static int save(const struct shell *sh, const char *key, const char *text)
{
	int ret;

	/* the shell ignores what does not fit into the line */
	if (sh->ctx->cmd_buff_len >= CONFIG_SHELL_CMD_BUFF_SIZE - 1) {
		shell_error(sh, "too long");
		return -E2BIG;
	}

	ret = settings_save_one(key, text, strlen(text));
	if (ret != 0) {
		shell_error(sh, "not stored: %d", ret);
		return -EIO;
	}

	k_sem_give(&wake);

	return 0;
}

static int cmd_url(const struct shell *sh, size_t argc, char **argv)
{
	const char *problem = check_url(argv[1]);

	ARG_UNUSED(argc);

	if (problem != NULL) {
		shell_error(sh, "%s", problem);
		return -EINVAL;
	}

	return save(sh, URL_KEY, argv[1]);
}

static int cmd_token(const struct shell *sh, size_t argc, char **argv)
{
	ARG_UNUSED(argc);

	if (!token_valid(argv[1])) {
		shell_error(sh, "only printable ASCII characters without spaces");
		return -EINVAL;
	}

	return save(sh, TOKEN_KEY, argv[1]);
}

/* Length of the URL up to the path */
static int host_end(const char *url)
{
	const char *host = strstr(url, "://");

	return host == NULL ? 0 : strlen("://") + (host - url) + strcspn(host + 3, "/?");
}

static int cmd_status(const struct shell *sh, size_t argc, char **argv)
{
	char text[VALUE_MAX];
	uint32_t waiting, dropped, sent, rejected;
	int64_t last_sent;
	bool has_token;
	bool in_url;
	int ret;

	ARG_UNUSED(argc);
	ARG_UNUSED(argv);

	ret = settings_get_val_len(TOKEN_KEY);
	if (ret < 0) {
		shell_error(sh, "token not readable: %d", ret);
		return -EIO;
	}
	has_token = ret > 0;

	ret = load(URL_KEY, text, sizeof(text));
	if (ret < 0) {
		shell_error(sh, "URL not readable: %d", ret);
		return -EIO;
	}

	in_url = strstr(text, TOKEN_PLACEHOLDER) != NULL;

	if (ret == 0) {
		shell_print(sh, "URL:   not set");
	} else {
		/* there could be a token or a password in it, even next to {token} */
		shell_print(sh, "URL:   %.*s/... (rest hidden, there could be a token in it)",
			    host_end(text), text);
	}

	if (has_token) {
		shell_print(sh, "token: set, sent in the %s",
			    in_url ? "URL" : "Authorization header");
	} else {
		shell_print(sh, "token: not set%s", in_url ? ", but the URL needs one" : "");
	}

	k_mutex_lock(&status_lock, K_FOREVER);
	format_state(status.state, status.code, text, sizeof(text));
	sent = status.sent;
	rejected = status.rejected;
	last_sent = status.last_sent;
	k_mutex_unlock(&status_lock);
	queue_count(&waiting, &dropped);

	shell_print(sh, "state: %s", text);
	shell_print(sh, "telegrams: %u sent, %u waiting, %u dropped, %u rejected", sent, waiting,
		    dropped, rejected);
	if (sent > 0) {
		shell_print(sh, "last sent %u s ago",
			    (uint32_t)((k_uptime_get() - last_sent) / MSEC_PER_SEC));
	}

	return 0;
}

SHELL_STATIC_SUBCMD_SET_CREATE(influx_commands,
	SHELL_CMD_ARG(status, NULL, "Show the settings and whether sending works", cmd_status, 1, 0),
	SHELL_CMD_ARG(token, NULL, "Store the token: token <token>", cmd_token, 2, 0),
	SHELL_CMD_ARG(url, NULL,
		      "Store the URL: url <url>\n"
		      "Write " TOKEN_PLACEHOLDER " where the token belongs. Without it, the token\n"
		      "is sent in the Authorization header.",
		      cmd_url, 2, 0),
	SHELL_SUBCMD_SET_END
);

SHELL_SUBCMD_ADD((ebus), influx, &influx_commands, "InfluxDB server", NULL, 0, 0);
