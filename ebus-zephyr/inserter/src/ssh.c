/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Shell over SSH, login with a key only. The keys are in the settings:
 *
 *   ssh/keys/host        private host key, generated on the first start
 *   ssh/keys/authorized  public key that may log in
 *
 * net_config_init_sshd() is not used, because it starts the server without an
 * authorized key, too, and cannot restart it.
 */

#include <errno.h>
#include <string.h>

#include <mbedtls/platform_util.h>

#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/net_ip.h>
#include <zephyr/net/ssh/keygen.h>
#include <zephyr/net/ssh/server.h>
#include <zephyr/net/socket.h>
#include <zephyr/settings/settings.h>
#include <zephyr/shell/shell_ssh.h>

#include "ssh.h"
/* private header of Zephyr, for the socket and the login state of a client */
#include "ssh_transport.h"

LOG_MODULE_REGISTER(ebus_ssh, LOG_LEVEL_INF);

#define HOST_KEY       0
#define AUTHORIZED_KEY 1
BUILD_ASSERT(CONFIG_SSH_MAX_HOST_KEYS > AUTHORIZED_KEY);

#define HOST_KEY_BITS 2048

/* The server has no timeout for the login. A connection that does nothing would
 * occupy one of the few slots forever.
 */
#define LOGIN_TIMEOUT_MS 30000
#define CHECK_INTERVAL   K_SECONDS(5)

static struct client {
	struct ssh_transport *transport;
	int64_t since;
} clients[CONFIG_SSH_SERVER_MAX_CLIENTS];

static K_MUTEX_DEFINE(clients_lock);
static atomic_t server_closed;

static K_THREAD_STACK_DEFINE(ssh_stack, 6144);
static struct k_thread ssh_thread;

static struct client *find_client(const struct ssh_transport *transport)
{
	ARRAY_FOR_EACH_PTR(clients, client) {
		if (client->transport == transport) {
			return client;
		}
	}

	return NULL;
}

static int on_server_event(struct ssh_server *sshd, const struct ssh_server_event *event,
			   void *user_data)
{
	struct client *client;

	k_mutex_lock(&clients_lock, K_FOREVER);

	switch (event->type) {
	case SSH_SERVER_EVENT_CLIENT_CONNECTED:
		client = find_client(NULL);
		if (client != NULL) {
			*client = (struct client){
				.transport = event->client_connected.transport,
				.since = k_uptime_get(),
			};
		}
		break;
	case SSH_SERVER_EVENT_CLIENT_DISCONNECTED:
		client = find_client(event->client_disconnected.transport);
		if (client != NULL) {
			*client = (struct client){0};
		}
		break;
	case SSH_SERVER_EVENT_CLOSED:
		memset(clients, 0, sizeof(clients));
		atomic_set(&server_closed, 1);
		break;
	default:
		break;
	}

	k_mutex_unlock(&clients_lock);

	return shell_sshd_event_callback(sshd, event, user_data);
}

/* Close connections that wait too long for their login.
 *
 * Only the receiving side is shut down here. The server then sees a closed
 * connection and cleans up in its own thread. Restarting the server instead
 * would fail for about 20 s, because the port stays in use for that long.
 */
static void close_stuck_logins(void)
{
	/* on_server_event() waits for the lock before the server closes a socket */
	k_mutex_lock(&clients_lock, K_FOREVER);
	ARRAY_FOR_EACH_PTR(clients, client) {
		if (client->transport == NULL || client->transport->authenticated ||
		    k_uptime_get() - client->since < LOGIN_TIMEOUT_MS) {
			continue;
		}

		LOG_WRN("no login within %d s, closing the connection",
			LOGIN_TIMEOUT_MS / MSEC_PER_SEC);
		(void)zsock_shutdown(client->transport->sock, ZSOCK_SHUT_RD);
	}
	k_mutex_unlock(&clients_lock);
}

/* Returns the length of the key, 0 or -ENOENT if there is none */
static ssize_t load_key(const char *name, uint8_t *buf, size_t size)
{
	ssize_t len = settings_load_one(name, buf, size);

	/* with ZMS this is the stored length, even if only a part fits into buf */
	return len > (ssize_t)size ? -EMSGSIZE : len;
}

static int load_host_key(uint8_t *buf, size_t size)
{
	ssize_t len = load_key("ssh/keys/host", buf, size);
	int ret;

	if (len > 0) {
		return ssh_keygen_import(HOST_KEY, true, SSH_HOST_KEY_FORMAT_DER, buf, len);
	}

	/* do not replace a key that is there but could not be read */
	if (len < 0 && len != -ENOENT) {
		return len;
	}

	LOG_INF("generating the host key, this can take 10 minutes");

	ret = ssh_keygen(HOST_KEY, SSH_HOST_KEY_TYPE_RSA, HOST_KEY_BITS);
	if (ret < 0) {
		return ret;
	}

	ret = ssh_keygen_export(HOST_KEY, true, SSH_HOST_KEY_FORMAT_DER, buf, size);
	if (ret < 0) {
		return ret;
	}

	return settings_save_one("ssh/keys/host", buf, ret);
}

static int load_authorized_key(uint8_t *buf, size_t size)
{
	ssize_t len = load_key("ssh/keys/authorized", buf, size);

	if (len <= 0) {
		return len < 0 ? len : -ENOENT;
	}

	return ssh_keygen_import(AUTHORIZED_KEY, false, SSH_HOST_KEY_FORMAT_DER, buf, len);
}

static int start_server(void)
{
	static const int authorized_keys[] = {AUTHORIZED_KEY};
	struct net_sockaddr_in6 addr = {
		.sin6_family = NET_AF_INET6,
		.sin6_port = net_htons(CONFIG_SSH_PORT),
	};

	atomic_clear(&server_closed);

	/* any user name, no password: the server then rejects password logins */
	return ssh_server_start(ssh_server_instance(0), (struct net_sockaddr *)&addr, HOST_KEY,
				NULL, NULL, authorized_keys, ARRAY_SIZE(authorized_keys),
				on_server_event, shell_sshd_transport_event_callback, NULL);
}

static void ssh_thread_main(void *p1, void *p2, void *p3)
{
	/* the DER form of a 2048 bit private key has about 1200 bytes */
	static uint8_t key[2048];
	int ret;

	ARG_UNUSED(p1);
	ARG_UNUSED(p2);
	ARG_UNUSED(p3);

	ret = load_authorized_key(key, sizeof(key));
	if (ret == -ENOENT) {
		LOG_WRN("SSH is off: no authorized key stored");
		return;
	} else if (ret < 0) {
		LOG_ERR("SSH is off: authorized key not usable: %d", ret);
		return;
	}

	ret = load_host_key(key, sizeof(key));
	mbedtls_platform_zeroize(key, sizeof(key));
	if (ret < 0) {
		LOG_ERR("SSH is off: no host key: %d", ret);
		return;
	}

	ret = start_server();
	if (ret < 0) {
		LOG_ERR("SSH server not started: %d", ret);
		return;
	}
	LOG_INF("SSH server started");

	while (true) {
		k_sleep(CHECK_INTERVAL);

		close_stuck_logins();

		if (atomic_get(&server_closed)) {
			ret = start_server();
			if (ret < 0) {
				LOG_ERR("SSH server not restarted: %d", ret);
			}
		}
	}
}

void ssh_start(void)
{
	k_thread_create(&ssh_thread, ssh_stack, K_THREAD_STACK_SIZEOF(ssh_stack), ssh_thread_main,
			NULL, NULL, NULL, K_LOWEST_APPLICATION_THREAD_PRIO, 0, K_NO_WAIT);
	k_thread_name_set(&ssh_thread, "ebus_ssh");
}
