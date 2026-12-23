/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * MCUboot goes back to the previous firmware on the next restart, unless the new one
 * has been confirmed. This restarts if nobody does that. It does not depend on the
 * update over SSH: firmware without it can be installed, too.
 */

#include <zephyr/dfu/mcuboot.h>
#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/sys/reboot.h>

#include "trial.h"

LOG_MODULE_REGISTER(ebus_trial, LOG_LEVEL_INF);

static void on_confirm_timeout(struct k_work *work)
{
	ARG_UNUSED(work);

	if (!boot_is_img_confirmed()) {
		LOG_ERR("firmware not confirmed, going back to the previous one");
		k_sleep(K_SECONDS(1));
		sys_reboot(SYS_REBOOT_COLD);
	}
}

static K_WORK_DELAYABLE_DEFINE(confirm_timeout, on_confirm_timeout);

void trial_start(void)
{
	if (!boot_is_img_confirmed()) {
		LOG_WRN("new firmware: run \"mcuboot confirm\" within %d s to keep it",
			CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT);
		k_work_schedule(&confirm_timeout, K_SECONDS(CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT));
	}
}
