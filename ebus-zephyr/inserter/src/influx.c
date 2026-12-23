/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Address of the InfluxDB server. Both values are in the settings:
 *
 *   influx/url    where to write, "{token}" in it stands for the token
 *   influx/token  sent in the Authorization header, if it is not in the URL
 */

#include <errno.h>
#include <string.h>

#include <zephyr/net/http/parser_url.h>
#include <zephyr/settings/settings.h>
#include <zephyr/shell/shell.h>

#define URL_KEY   "influx/url"
#define TOKEN_KEY "influx/token"

#define TOKEN_PLACEHOLDER "{token}"

/* The shell takes no longer lines */
#define VALUE_MAX CONFIG_SHELL_CMD_BUFF_SIZE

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
	} else if (in_url) {
		shell_print(sh, "URL:   %s", text);
	} else {
		/* the token might be written directly into the URL */
		shell_print(sh, "URL:   %.*s/... (rest hidden, there could be a token in it)",
			    host_end(text), text);
	}

	if (has_token) {
		shell_print(sh, "token: set, sent in the %s",
			    in_url ? "URL" : "Authorization header");
	} else {
		shell_print(sh, "token: not set%s", in_url ? ", but the URL needs one" : "");
	}

	return 0;
}

SHELL_STATIC_SUBCMD_SET_CREATE(influx_commands,
	SHELL_CMD_ARG(status, NULL, "Show the settings, without the token", cmd_status, 1, 0),
	SHELL_CMD_ARG(token, NULL, "Store the token: token <token>", cmd_token, 2, 0),
	SHELL_CMD_ARG(url, NULL,
		      "Store the URL: url <url>\n"
		      "Write " TOKEN_PLACEHOLDER " where the token belongs. Without it, the token\n"
		      "is sent in the Authorization header.",
		      cmd_url, 2, 0),
	SHELL_SUBCMD_SET_END
);

SHELL_SUBCMD_ADD((ebus), influx, &influx_commands, "InfluxDB server", NULL, 0, 0);
