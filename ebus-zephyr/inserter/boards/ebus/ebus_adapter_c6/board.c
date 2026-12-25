/*
 * SPDX-License-Identifier: Apache-2.0
 */

#include <zephyr/device.h>
#include <zephyr/devicetree.h>
#include <zephyr/init.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/ethernet.h>

#include <esp_mac.h>
#include <hal/uart_ll.h>
#include <hal/wdt_hal.h>

LOG_MODULE_REGISTER(ebus_board, LOG_LEVEL_INF);

/*
 * Depending on the power supply, the eBUS receive signal carries spikes of 1
 * to 6 us at twice the mains frequency, which flip bits. Zephyr's UART driver
 * has no setting for the glitch filter, so turn it on here with the longest
 * time, 255 cycles of the 8 MHz UART clock or 32 us. A bit at 2400 baud takes
 * 417 us.
 */
void board_late_init_hook(void)
{
	uart_dev_t *uart = (uart_dev_t *)DT_REG_ADDR(DT_NODELABEL(uart1));

	uart->rx_filt.glitch_filt = UINT8_MAX;
	uart->rx_filt.glitch_filt_en = 1;
	uart_ll_update(uart);
}

#if defined(CONFIG_WDT_ESP32) && defined(CONFIG_BOOTLOADER_MCUBOOT)
/*
 * MCUboot starts a watchdog, see sysbuild/mcuboot.conf. The clock driver resets
 * the timer it belongs to, which stops it. So start it again right after that, to
 * have no gap until the app takes over.
 */
#define WATCHDOG_TIMEOUT_MS 30000
/* 1 ms at 40 MHz, the same as in the watchdog driver */
#define WATCHDOG_PRESCALER  40000

static int restart_watchdog(void)
{
	wdt_hal_context_t hal;

	wdt_hal_init(&hal, WDT_MWDT0, WATCHDOG_PRESCALER, false);
	wdt_hal_write_protect_disable(&hal);
	wdt_hal_config_stage(&hal, WDT_STAGE0, WATCHDOG_TIMEOUT_MS, WDT_STAGE_ACTION_RESET_SYSTEM);
	wdt_hal_enable(&hal);
	wdt_hal_write_protect_enable(&hal);

	return 0;
}

BUILD_ASSERT(CONFIG_CLOCK_CONTROL_INIT_PRIORITY < 31);
SYS_INIT(restart_watchdog, PRE_KERNEL_1, 31);
#endif

#ifdef CONFIG_ETH_W5500
#define W5500_NODE DT_NODELABEL(w5500)

/*
 * The W5500 has no MAC address of its own. Use the one that Espressif assigned to the
 * chip for Ethernet, before the network stack reads it from the driver.
 */
static int w5500_set_mac(void)
{
	const struct device *dev = DEVICE_DT_GET(W5500_NODE);
	const struct ethernet_api *api = dev->api;
	struct ethernet_config config;

	if (!device_is_ready(dev)) {
		return 0;
	}

	if (esp_read_mac(config.mac_address.addr, ESP_MAC_ETH) != ESP_OK ||
	    api->set_config(dev, NULL, ETHERNET_CONFIG_TYPE_MAC_ADDRESS, &config) != 0) {
		LOG_ERR("MAC address for Ethernet not set");
	}

	return 0;
}

BUILD_ASSERT(CONFIG_ETH_INIT_PRIORITY < 65);
BUILD_ASSERT(CONFIG_NET_INIT_PRIO > 65);
SYS_INIT(w5500_set_mac, POST_KERNEL, 65);
#endif
