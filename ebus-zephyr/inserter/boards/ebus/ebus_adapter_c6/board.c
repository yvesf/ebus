/*
 * SPDX-License-Identifier: Apache-2.0
 */

#include <zephyr/devicetree.h>
#include <zephyr/init.h>

#include <hal/uart_ll.h>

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
