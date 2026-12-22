/*
 * SPDX-License-Identifier: Apache-2.0
 */

#ifndef WIFI_H_
#define WIFI_H_

/* Connects to the network stored in the settings, if there is one. Can block
 * for about a second. The driver reconnects by itself.
 */
void wifi_start(void);

#endif
