/*
 * SPDX-License-Identifier: Apache-2.0
 */

#ifndef CLOCK_H_
#define CLOCK_H_

#include <stdbool.h>
#include <stdint.h>

/* Sets the clock (SYS_CLOCK_REALTIME) over the network, in the background and
 * from then on every hour.
 */
void clock_start(void);

/* Converts k_uptime_get() to milliseconds since 1970. Returns false if the time
 * is not known yet.
 */
bool clock_from_uptime(int64_t uptime, int64_t *time);

#endif
