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

void wifi_start(void)
{
	int ret;

	net_mgmt_init_event_callback(&wifi_cb, on_wifi_event,
				     NET_EVENT_WIFI_CONNECT_RESULT |
				     NET_EVENT_WIFI_DISCONNECT_RESULT);
	net_mgmt_add_event_callback(&wifi_cb);

	/* the address can be used from here on */
	net_mgmt_init_event_callback(&ipv6_cb, on_ipv6_event, NET_EVENT_IPV6_DAD_SUCCEED);
	net_mgmt_add_event_callback(&ipv6_cb);

	if (wifi_credentials_is_empty()) {
		LOG_WRN("no network stored, add one with \"wifi cred add\"");
		return;
	}

	ret = net_mgmt(NET_REQUEST_WIFI_CONNECT_STORED, net_if_get_wifi_sta(), NULL, 0);
	if (ret < 0) {
		LOG_ERR("connecting failed: %d", ret);
	}
}
