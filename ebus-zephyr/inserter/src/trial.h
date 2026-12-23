/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * New firmware runs on trial until "mcuboot confirm"
 */

#ifndef EBUS_TRIAL_H_
#define EBUS_TRIAL_H_

/* If the running firmware is not confirmed yet, replace it with the previous one
 * after CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT.
 */
void trial_start(void);

#endif /* EBUS_TRIAL_H_ */
