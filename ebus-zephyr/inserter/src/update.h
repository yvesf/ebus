/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Firmware update over SSH
 */

#ifndef EBUS_UPDATE_H_
#define EBUS_UPDATE_H_

/* Accept updates. New firmware that nobody confirms is replaced with the
 * previous one after CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT.
 */
void update_start(void);

#endif /* EBUS_UPDATE_H_ */
