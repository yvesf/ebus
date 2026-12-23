/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Connects to the stored Wi-Fi network and logs the state of the connection.
 */

#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/net_event.h>
#include <zephyr/net/net_if.h>
#include <zephyr/net/net_ip.h>
#include <zephyr/net/net_mgmt.h>
#include <zephyr/net/wifi_credentials.h>
#include <zephyr/net/wifi_mgmt.h>

#include "wifi.h"

LOG_MODULE_REGISTER(ebus_wifi, LOG_LEVEL_INF);

static struct net_mgmt_event_callback wifi_cb;
static struct net_mgmt_event_callback ipv6_cb;

/* When to try again, 0 if the driver is connecting or there is no network */
static int64_t retry_at;

#define RETRY_INTERVAL_MS 10000

static const char *conn_status_txt(enum wifi_conn_status status)
{
	switch (status) {
	case WIFI_STATUS_CONN_WRONG_PASSWORD:
		return "wrong passphrase";
	case WIFI_STATUS_CONN_TIMEOUT:
		return "timeout";
	case WIFI_STATUS_CONN_AP_NOT_FOUND:
		return "network not found or its security type does not match";
	default:
		return "rejected";
	}
}

static void on_wifi_event(struct net_mgmt_event_callback *cb, uint64_t event, struct net_if *iface)
{
	const struct wifi_status *status = cb->info;

	ARG_UNUSED(iface);

	if (status == NULL) {
		return;
	}

	if (event == NET_EVENT_WIFI_DISCONNECT_RESULT) {
		LOG_WRN("disconnected: %s", wifi_disconn_reason_txt(status->disconn_reason));
	} else if (status->conn_status == WIFI_STATUS_CONN_SUCCESS) {
		LOG_INF("connected");
	} else {
		LOG_WRN("connection failed: %s", conn_status_txt(status->conn_status));
	}
}

static void on_ipv6_event(struct net_mgmt_event_callback *cb, uint64_t event, struct net_if *iface)
{
	char text[NET_IPV6_ADDR_LEN];

	ARG_UNUSED(event);
	ARG_UNUSED(iface);

	if (cb->info == NULL) {
		return;
	}

	LOG_INF("address %s", net_addr_ntop(NET_AF_INET6, cb->info, text, sizeof(text)));
}

/* Once the driver has started to connect, it keeps trying by itself. But if it
 * could not start, it does nothing more, and NET_REQUEST_WIFI_CONNECT_STORED does
 * not return that error. So look at the state afterwards.
 */
static void connect_stored(void)
{
	struct net_if *iface = net_if_get_wifi_sta();
	struct wifi_iface_status status = {.state = WIFI_STATE_DISCONNECTED};

	retry_at = 0;

	if (wifi_credentials_is_empty()) {
		LOG_WRN("no network stored, add one with \"wifi cred add\"");
		return;
	}

	(void)net_mgmt(NET_REQUEST_WIFI_CONNECT_STORED, iface, NULL, 0);
	(void)net_mgmt(NET_REQUEST_WIFI_IFACE_STATUS, iface, &status, sizeof(status));

	if (status.state < WIFI_STATE_SCANNING) {
		LOG_ERR("connecting could not be started, next try in %d s",
			RETRY_INTERVAL_MS / MSEC_PER_SEC);
		retry_at = k_uptime_get() + RETRY_INTERVAL_MS;
	}
}

void wifi_start(void)
{
	net_mgmt_init_event_callback(&wifi_cb, on_wifi_event,
				     NET_EVENT_WIFI_CONNECT_RESULT |
				     NET_EVENT_WIFI_DISCONNECT_RESULT);
	net_mgmt_add_event_callback(&wifi_cb);

	/* the address can be used from here on */
	net_mgmt_init_event_callback(&ipv6_cb, on_ipv6_event, NET_EVENT_IPV6_DAD_SUCCEED);
	net_mgmt_add_event_callback(&ipv6_cb);

	connect_stored();
}

void wifi_check(void)
{
	if (retry_at != 0 && k_uptime_get() >= retry_at) {
		connect_stored();
	}
}
