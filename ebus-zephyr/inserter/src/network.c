/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * What Wi-Fi and Ethernet have in common: logs the addresses and lets the other
 * interface take over when one loses its link.
 */

#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/dns_resolve.h>
#include <zephyr/net/net_event.h>
#include <zephyr/net/net_if.h>
#include <zephyr/net/net_ip.h>
#include <zephyr/net/net_mgmt.h>

#include "network.h"

LOG_MODULE_REGISTER(ebus_network, LOG_LEVEL_INF);

#define ROUTER_CHECK_PERIOD K_SECONDS(5)

static struct net_mgmt_event_callback if_cb;
static struct net_mgmt_event_callback ipv6_cb;

static const char *type_txt(struct net_if *iface)
{
	return net_if_is_wifi(iface) ? "Wi-Fi" : "Ethernet";
}

/* Zephyr keeps the prefixes and the router of an interface without link until they
 * expire. If both interfaces are in the same network, everything could then still be
 * sent to the dead one, including the answers to SSH connections over the other one.
 *
 * The DNS server belongs to the interface that received it first. When the other one
 * receives the same server, Zephyr ignores that, so it has to be removed as well.
 */
static void forget_network(struct net_if *iface)
{
	struct net_if_ipv6 *ipv6 = iface->config.ip.ipv6;
	struct net_if_router *router;

	if (ipv6 != NULL) {
		ARRAY_FOR_EACH_PTR(ipv6->prefix, prefix) {
			if (prefix->is_used) {
				struct net_in6_addr addr = prefix->prefix;

				(void)net_if_ipv6_prefix_rm(iface, &addr, prefix->len);
			}
		}
	}

	while ((router = net_if_ipv6_router_find_default(iface, NULL)) != NULL) {
		if (!net_if_ipv6_router_rm(router)) {
			break;
		}
	}

	(void)dns_resolve_remove(dns_resolve_get_default(), net_if_get_by_iface(iface));
}

/* The DNS server comes with the next router advertisement. Ask for one instead of
 * waiting for up to several minutes.
 */
static void ask_for_router(struct net_if *iface, void *user_data)
{
	if (iface != user_data && net_if_is_up(iface)) {
		net_if_start_rs(iface);
	}
}

static bool has_dns_server(void)
{
	const struct dns_resolve_context *dns = dns_resolve_get_default();

	ARRAY_FOR_EACH_PTR(dns->servers, server) {
		if (server->dns_server_addr.ss_family != 0) {
			return true;
		}
	}

	return false;
}

/* Zephyr asks for a router only for a few seconds after the link comes up. If the
 * switch does not forward anything yet at that time, the interface has no address until
 * the router sends its next advertisement on its own, which takes minutes. So keep
 * asking, also if there is no DNS server after the other interface lost its link.
 */
static void ask_again(struct net_if *iface, void *user_data)
{
	ARG_UNUSED(user_data);

	if (net_if_is_up(iface) &&
	    (net_if_ipv6_router_find_default(iface, NULL) == NULL || !has_dns_server())) {
		net_if_start_rs(iface);
	}
}

static void check_routers(struct k_work *work)
{
	net_if_foreach(ask_again, NULL);
	(void)k_work_reschedule(k_work_delayable_from_work(work), ROUTER_CHECK_PERIOD);
}

static K_WORK_DELAYABLE_DEFINE(router_check, check_routers);

static void on_if_event(struct net_mgmt_event_callback *cb, uint64_t event, struct net_if *iface)
{
	ARG_UNUSED(cb);

	if (event == NET_EVENT_IF_UP) {
		LOG_INF("%s: link up", type_txt(iface));
		return;
	}

	LOG_WRN("%s: link down", type_txt(iface));

	/* it can be back already, and its new prefixes have to stay */
	if (!net_if_is_up(iface)) {
		forget_network(iface);
	}
	net_if_foreach(ask_for_router, iface);
}

static void on_ipv6_event(struct net_mgmt_event_callback *cb, uint64_t event, struct net_if *iface)
{
	char text[NET_IPV6_ADDR_LEN];

	ARG_UNUSED(event);

	if (cb->info == NULL) {
		return;
	}

	LOG_INF("%s: address %s", type_txt(iface),
		net_addr_ntop(NET_AF_INET6, cb->info, text, sizeof(text)));
}

void network_start(void)
{
	net_mgmt_init_event_callback(&if_cb, on_if_event, NET_EVENT_IF_UP | NET_EVENT_IF_DOWN);
	net_mgmt_add_event_callback(&if_cb);

	/* the address can be used from here on */
	net_mgmt_init_event_callback(&ipv6_cb, on_ipv6_event, NET_EVENT_IPV6_DAD_SUCCEED);
	net_mgmt_add_event_callback(&ipv6_cb);

	(void)k_work_schedule(&router_check, ROUTER_CHECK_PERIOD);
}
