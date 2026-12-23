/*
 * SPDX-License-Identifier: Apache-2.0
 */

#ifndef INFLUX_H_
#define INFLUX_H_

/* Sends the telegrams in the queue to the InfluxDB server from the settings, in
 * the background.
 */
void influx_start(void);

#endif
