/*
 * SPDX-License-Identifier: Apache-2.0
 */

#include <zephyr/device.h>
#include <zephyr/devicetree.h>
#include <zephyr/drivers/gpio.h>
#include <zephyr/drivers/pinctrl.h>
#include <zephyr/drivers/spi.h>
#include <zephyr/dt-bindings/pinctrl/esp32c6-pinctrl.h>
#include <zephyr/init.h>
#include <zephyr/kernel.h>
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

#define W5500_VERSIONR       0x0039
#define W5500_VERSIONR_VALUE 0x04

/* Some modules need much longer after a reset than the 1 ms in the datasheet */
#define W5500_START_TIMEOUT_MS 100

static bool w5500_answers(const struct spi_dt_spec *spi)
{
	uint8_t request[] = {W5500_VERSIONR >> 8, W5500_VERSIONR & 0xff, 0, 0};
	uint8_t answer[sizeof(request)] = {0};
	const struct spi_buf tx_buf = {.buf = request, .len = sizeof(request)};
	const struct spi_buf rx_buf = {.buf = answer, .len = sizeof(answer)};
	const struct spi_buf_set tx = {.buffers = &tx_buf, .count = 1};
	const struct spi_buf_set rx = {.buffers = &rx_buf, .count = 1};

	return spi_transceive_dt(spi, &tx, &rx) == 0 && answer[3] == W5500_VERSIONR_VALUE;
}

/*
 * MISO of the Ethernet module is on GPIO0 or GPIO21, depending on the version of the
 * board. The documentation does not say which version has which, so try both before
 * the Ethernet driver starts.
 */
static int w5500_find_miso(void)
{
	static const struct {
		pinctrl_soc_pin_t pin;
		uint8_t gpio;
	} candidates[] = {
		{.pin.pinmux = SPIM2_MISO_GPIO21, .gpio = 21},
		/* the last one stays connected if there is no module */
		{.pin.pinmux = SPIM2_MISO_GPIO0, .gpio = 0},
	};
	const struct spi_dt_spec spi = SPI_DT_SPEC_GET(W5500_NODE, SPI_WORD_SET(8));
	const struct gpio_dt_spec reset = GPIO_DT_SPEC_GET(W5500_NODE, reset_gpios);
	k_timepoint_t end;

	if (!spi_is_ready_dt(&spi) || !gpio_is_ready_dt(&reset)) {
		LOG_ERR("SPI for the Ethernet module not ready");
		return 0;
	}

	(void)gpio_pin_configure_dt(&reset, GPIO_OUTPUT_ACTIVE);
	k_msleep(1);
	(void)gpio_pin_set_dt(&reset, 0);

	end = sys_timepoint_calc(K_MSEC(W5500_START_TIMEOUT_MS));
	do {
		k_msleep(2);

		ARRAY_FOR_EACH_PTR(candidates, candidate) {
			(void)pinctrl_configure_pins(&candidate->pin, 1, PINCTRL_REG_NONE);
			if (w5500_answers(&spi)) {
				LOG_INF("Ethernet module found, MISO on GPIO%u", candidate->gpio);
				return 0;
			}
		}
	} while (!sys_timepoint_expired(end));

	LOG_WRN("no Ethernet module found");

	return 0;
}

BUILD_ASSERT(CONFIG_SPI_INIT_PRIORITY < 55);
BUILD_ASSERT(CONFIG_ETH_INIT_PRIORITY > 55);
SYS_INIT(w5500_find_miso, POST_KERNEL, 55);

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
