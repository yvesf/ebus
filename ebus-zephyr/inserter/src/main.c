/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Listens on the eBUS, logs the decoded telegrams and queues them for InfluxDB.
 */

#include <zephyr/app_version.h>
#include <zephyr/device.h>
#include <zephyr/drivers/gpio.h>
#include <zephyr/drivers/uart.h>
#include <zephyr/drivers/watchdog.h>
#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/logging/log_ctrl.h>
#include <zephyr/settings/settings.h>

#include "clock.h"
#include "ebus.h"
#include "influx.h"
#include "network.h"
#include "queue.h"
#include "ssh.h"
#include "trial.h"
#include "update.h"
#include "wifi.h"

LOG_MODULE_REGISTER(ebus_inserter, CONFIG_EBUS_INSERTER_LOG_LEVEL);

/* The longest line in the recorded dumps has 244 characters. */
#define TEXT_MAX 512

/* An idle bus carries a SYN roughly every 40 ms. */
#define SYN_TIMEOUT K_SECONDS(5)

static const struct device *const ebus_uart = DEVICE_DT_GET(DT_ALIAS(ebus_uart));
static const struct gpio_dt_spec led = GPIO_DT_SPEC_GET(DT_ALIAS(led0), gpios);

K_MSGQ_DEFINE(rx_queue, sizeof(uint8_t), 256, 1);
static atomic_t rx_dropped;

static void ebus_uart_isr(const struct device *dev, void *user_data)
{
	uint8_t buf[16];
	int len;

	ARG_UNUSED(user_data);

	uart_irq_update(dev);
	if (uart_irq_rx_ready(dev) <= 0) {
		return;
	}

	while ((len = uart_fifo_read(dev, buf, sizeof(buf))) > 0) {
		for (int i = 0; i < len; i++) {
			if (k_msgq_put(&rx_queue, &buf[i], K_NO_WAIT) != 0) {
				atomic_inc(&rx_dropped);
			}
		}
	}
}

/* The main loop feeds the watchdog at least every SYN_TIMEOUT. */
#define WATCHDOG_TIMEOUT_MS 30000

#ifdef CONFIG_WATCHDOG
static const struct device *const watchdog = DEVICE_DT_GET(DT_ALIAS(watchdog0));

/* Runs right after the driver of the watchdog. So new firmware that hangs in one
 * of the other drivers is replaced with the previous one, too.
 */
static int watchdog_start(void)
{
	const struct wdt_timeout_cfg timeout = {
		/* the ESP32 driver only restarts after twice this time */
		.window.max = WATCHDOG_TIMEOUT_MS / 2,
		.flags = WDT_FLAG_RESET_SOC,
	};
	int ret;

	if (!device_is_ready(watchdog)) {
		ret = -ENODEV;
		goto out;
	}

	ret = wdt_install_timeout(watchdog, &timeout);
	if (ret >= 0) {
		ret = wdt_setup(watchdog, 0);
	}

out:
	if (ret < 0) {
		LOG_ERR("no watchdog: %d", ret);
	}

	return 0;
}

BUILD_ASSERT(CONFIG_KERNEL_INIT_PRIORITY_DEVICE < 51);
SYS_INIT(watchdog_start, PRE_KERNEL_1, 51);

static void watchdog_feed(void)
{
	(void)wdt_feed(watchdog, 0);
}
#else
static void watchdog_feed(void)
{
}
#endif

/* called by the Rust code */
FUNC_NORETURN void ebus_panic(uint32_t line)
{
	LOG_PANIC();
	LOG_ERR("Rust panic in line %u", line);
	k_panic();
	CODE_UNREACHABLE;
}

/* Fixes the time now, so that it stays the same when the clock is corrected before
 * the telegram is sent again.
 */
static void queue_telegram(const uint8_t *data, size_t len)
{
	int64_t time = k_uptime_get();
	bool is_uptime = !clock_from_uptime(time, &time);

	queue_put(data, len, time, is_uptime);
}

static void handle_telegram(const uint8_t *data, size_t len)
{
	static char text[TEXT_MAX];

	/* single bytes are failed arbitrations */
	if (len < 2) {
		return;
	}

	gpio_pin_toggle_dt(&led);
	LOG_HEXDUMP_DBG(data, len, "telegram");

	switch (ebus_decode(data, len, text, sizeof(text))) {
	case EBUS_DECODED:
		LOG_DBG("%s", text);
		if (IS_ENABLED(CONFIG_EBUS_INSERTER_INFLUX)) {
			queue_telegram(data, len);
		}
		break;
	case EBUS_UNKNOWN:
		LOG_DBG("no definition: %s", text);
		break;
	default:
		LOG_WRN("discarded: %s", text);
		break;
	}
}

int main(void)
{
	int64_t last_syn = k_uptime_get();
	int ret;

	LOG_INF("version %s %s", APP_VERSION_STRING, STRINGIFY(APP_BUILD_VERSION));

	if (IS_ENABLED(CONFIG_EBUS_INSERTER_TRIAL)) {
		trial_start();
	}

	if (!device_is_ready(ebus_uart) || !gpio_is_ready_dt(&led)) {
		LOG_ERR("devices not ready");
		return -ENODEV;
	}

	ret = gpio_pin_configure_dt(&led, GPIO_OUTPUT_INACTIVE);
	if (ret < 0) {
		LOG_ERR("LED setup failed: %d", ret);
		return ret;
	}

	/* listening works without settings, so carry on after an error */
	ret = settings_subsys_init();
	if (ret < 0) {
		LOG_ERR("settings not available: %d", ret);
	}

	if (IS_ENABLED(CONFIG_NETWORKING)) {
		network_start();
	}
	/* can block longer than rx_queue lasts, so before the UART is started */
	if (IS_ENABLED(CONFIG_WIFI)) {
		wifi_start();
	}
	if (IS_ENABLED(CONFIG_SSH_SERVER)) {
		ssh_start();
	}
	if (IS_ENABLED(CONFIG_EBUS_INSERTER_UPDATE)) {
		update_start();
	}
	if (IS_ENABLED(CONFIG_SNTP)) {
		clock_start();
	}
	if (IS_ENABLED(CONFIG_EBUS_INSERTER_INFLUX)) {
		influx_start();
	}

	ret = uart_irq_callback_user_data_set(ebus_uart, ebus_uart_isr, NULL);
	if (ret < 0) {
		LOG_ERR("UART setup failed: %d", ret);
		return ret;
	}
	uart_irq_rx_enable(ebus_uart);

	LOG_INF("listening on %s", ebus_uart->name);

	while (true) {
		const uint8_t *data;
		size_t len;
		uint8_t byte;
		atomic_val_t dropped;

		watchdog_feed();
		if (IS_ENABLED(CONFIG_WIFI)) {
			wifi_check();
		}

		ret = k_msgq_get(&rx_queue, &byte, SYN_TIMEOUT);

		dropped = atomic_clear(&rx_dropped);
		if (dropped > 0) {
			LOG_WRN("dropped %ld bytes", (long)dropped);
		}

		if (k_uptime_get() - last_syn >= k_ticks_to_ms_floor64(SYN_TIMEOUT.ticks)) {
			LOG_WRN("no SYN received, is the eBUS connected?");
			last_syn = k_uptime_get();
		}

		if (ret != 0) {
			continue;
		}

		if (byte == EBUS_SYN) {
			last_syn = k_uptime_get();
		}

		switch (ebus_push(byte, &data, &len)) {
		case EBUS_FRAME:
			handle_telegram(data, len);
			break;
		case EBUS_OVERFLOW:
			LOG_WRN("telegram too long, discarded");
			break;
		default:
			break;
		}
	}

	return 0;
}
