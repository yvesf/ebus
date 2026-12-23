/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Received telegrams that have not been sent yet. When it is full, the oldest
 * ones are dropped. All functions can be called from any thread.
 */

#ifndef QUEUE_H_
#define QUEUE_H_

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* MAX_TELEGRAM in ebus-rust/core */
#define TELEGRAM_MAX 128

struct queue_entry {
	/* When the telegram was received, in milliseconds since 1970. If the clock was
	 * not set at that moment, k_uptime_get().
	 */
	int64_t time;
	bool is_uptime;
	size_t len;
	uint8_t data[TELEGRAM_MAX];
};

/* Does not wait for the network, only for others that access the queue. */
void queue_put(const uint8_t *data, size_t len, int64_t time, bool is_uptime);

/* Position of the oldest telegram */
uint32_t queue_start(void);

/* Reads the telegram at pos and moves pos to the next one. If the telegram at
 * pos has been dropped, it continues with the oldest one. Returns false at the end.
 */
bool queue_read(uint32_t *pos, struct queue_entry *entry);

/* Removes the telegrams before pos. */
void queue_remove(uint32_t pos);

void queue_clear(void);

/* Number of telegrams in the queue, and of those dropped since the start */
void queue_count(uint32_t *waiting, uint32_t *dropped);

#endif
