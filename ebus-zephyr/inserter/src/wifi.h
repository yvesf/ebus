/*
 * SPDX-License-Identifier: Apache-2.0
 */

#ifndef WIFI_H_
#define WIFI_H_

/* Connects to the network stored in the settings, if there is one. Can block
 * for about a second. The driver reconnects by itself.
 */
void wifi_start(void);

/* Tries again if connecting could not be started. To be called regularly, can
 * then block like wifi_start().
 */
void wifi_check(void);

#endif
