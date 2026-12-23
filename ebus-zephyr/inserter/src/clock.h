/*
 * SPDX-License-Identifier: Apache-2.0
 */

#ifndef CLOCK_H_
#define CLOCK_H_

/* Sets the clock (SYS_CLOCK_REALTIME) over the network, in the background and
 * from then on every hour.
 */
void clock_start(void);

#endif
