/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Listens on the eBUS and logs every telegram seen between two SYN bytes.
 */

#include <zephyr/device.h>
#include <zephyr/drivers/gpio.h>
#include <zephyr/drivers/uart.h>
#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>

LOG_MODULE_REGISTER(ebus_inserter, LOG_LEVEL_INF);

#define EBUS_SYN 0xaa

/* Raw bytes including escape sequences, CRCs, ACKs and the slave's answer. */
#define TELEGRAM_MAX 128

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

static void handle_telegram(const uint8_t *data, size_t len)
{
	gpio_pin_toggle_dt(&led);
	LOG_HEXDUMP_INF(data, len, "telegram");

	/* TODO: unescape, check the CRC, decode and send to the database */
}

int main(void)
{
	uint8_t telegram[TELEGRAM_MAX];
	size_t len = 0;
	bool synced = false;
	bool overflow = false;
	int64_t last_syn = k_uptime_get();
	int ret;

	if (!device_is_ready(ebus_uart) || !gpio_is_ready_dt(&led)) {
		LOG_ERR("devices not ready");
		return -ENODEV;
	}

	ret = gpio_pin_configure_dt(&led, GPIO_OUTPUT_INACTIVE);
	if (ret < 0) {
		LOG_ERR("LED setup failed: %d", ret);
		return ret;
	}

	ret = uart_irq_callback_user_data_set(ebus_uart, ebus_uart_isr, NULL);
	if (ret < 0) {
		LOG_ERR("UART setup failed: %d", ret);
		return ret;
	}
	uart_irq_rx_enable(ebus_uart);

	LOG_INF("listening on %s", ebus_uart->name);

	while (true) {
		uint8_t byte;
		atomic_val_t dropped;

		ret = k_msgq_get(&rx_queue, &byte, SYN_TIMEOUT);

		dropped = atomic_clear(&rx_dropped);
		if (dropped > 0) {
			LOG_WRN("dropped %ld bytes", (long)dropped);
			synced = false;
		}

		if (k_uptime_get() - last_syn >= k_ticks_to_ms_floor64(SYN_TIMEOUT.ticks)) {
			LOG_WRN("no SYN received, is the eBUS connected?");
			last_syn = k_uptime_get();
			synced = false;
		}

		if (ret != 0) {
			continue;
		}

		if (byte == EBUS_SYN) {
			if (overflow) {
				LOG_WRN("telegram too long, discarded");
			} else if (synced && len > 0) {
				handle_telegram(telegram, len);
			}
			last_syn = k_uptime_get();
			synced = true;
			overflow = false;
			len = 0;
		} else if (!synced) {
			/* started in the middle of a telegram */
		} else if (len < sizeof(telegram)) {
			telegram[len++] = byte;
		} else {
			overflow = true;
		}
	}

	return 0;
}
