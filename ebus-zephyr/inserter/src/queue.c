/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * A ring of telegrams with different lengths. Positions count all bytes ever
 * written. So the reader notices when the telegram it was at has been dropped.
 */

#include <string.h>

#include <zephyr/kernel.h>
#include <zephyr/sys/util.h>

#include "queue.h"

#define SIZE CONFIG_EBUS_INSERTER_QUEUE_SIZE
/* so that positions can overflow */
BUILD_ASSERT(IS_POWER_OF_TWO(SIZE));

struct header {
	int64_t time;
	uint8_t len;
	bool is_uptime;
} __packed;

BUILD_ASSERT(TELEGRAM_MAX <= UINT8_MAX);
BUILD_ASSERT(SIZE >= sizeof(struct header) + TELEGRAM_MAX);

static uint8_t ring[SIZE];
static uint32_t start;
static uint32_t end;
static uint32_t waiting;
static uint32_t dropped;

static K_MUTEX_DEFINE(lock);

static void copy_in(uint32_t pos, const void *data, size_t len)
{
	size_t offset = pos % SIZE;
	size_t first = MIN(len, SIZE - offset);

	memcpy(&ring[offset], data, first);
	memcpy(ring, (const uint8_t *)data + first, len - first);
}

static void copy_out(uint32_t pos, void *data, size_t len)
{
	size_t offset = pos % SIZE;
	size_t first = MIN(len, SIZE - offset);

	memcpy(data, &ring[offset], first);
	memcpy((uint8_t *)data + first, ring, len - first);
}

static void remove_oldest(void)
{
	struct header header;

	copy_out(start, &header, sizeof(header));
	start += sizeof(header) + header.len;
	waiting--;
}

void queue_put(const uint8_t *data, size_t len, int64_t time, bool is_uptime)
{
	const struct header header = {.time = time, .len = len, .is_uptime = is_uptime};

	if (len > TELEGRAM_MAX) {
		return;
	}

	k_mutex_lock(&lock, K_FOREVER);

	while (SIZE - (end - start) < sizeof(header) + len) {
		remove_oldest();
		dropped++;
	}

	copy_in(end, &header, sizeof(header));
	copy_in(end + sizeof(header), data, len);
	end += sizeof(header) + len;
	waiting++;

	k_mutex_unlock(&lock);
}

uint32_t queue_start(void)
{
	uint32_t pos;

	k_mutex_lock(&lock, K_FOREVER);
	pos = start;
	k_mutex_unlock(&lock);

	return pos;
}

bool queue_read(uint32_t *pos, struct queue_entry *entry)
{
	struct header header;
	bool found;

	k_mutex_lock(&lock, K_FOREVER);

	if ((int32_t)(*pos - start) < 0) {
		*pos = start;
	}

	found = *pos != end;
	if (found) {
		copy_out(*pos, &header, sizeof(header));
		entry->time = header.time;
		entry->is_uptime = header.is_uptime;
		entry->len = header.len;
		copy_out(*pos + sizeof(header), entry->data, header.len);
		*pos += sizeof(header) + header.len;
	}

	k_mutex_unlock(&lock);

	return found;
}

void queue_remove(uint32_t pos)
{
	k_mutex_lock(&lock, K_FOREVER);
	while ((int32_t)(pos - start) > 0) {
		remove_oldest();
	}
	k_mutex_unlock(&lock);
}

void queue_clear(void)
{
	k_mutex_lock(&lock, K_FOREVER);
	start = end;
	waiting = 0;
	k_mutex_unlock(&lock);
}

void queue_count(uint32_t *now_waiting, uint32_t *now_dropped)
{
	k_mutex_lock(&lock, K_FOREVER);
	*now_waiting = waiting;
	*now_dropped = dropped;
	k_mutex_unlock(&lock);
}
