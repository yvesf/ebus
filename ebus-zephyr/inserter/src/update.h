/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Firmware update over SSH
 */

#ifndef EBUS_UPDATE_H_
#define EBUS_UPDATE_H_

/* Accept updates. The new firmware first runs on trial, see trial.h. */
void update_start(void);

#endif /* EBUS_UPDATE_H_ */
