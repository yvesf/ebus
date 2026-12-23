/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Gets the time from an NTP server. The adapter has no clock that runs without
 * power, so the time is not known until the first answer.
 */

/* for gmtime_r() */
#undef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L

#include <time.h>

#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/sntp.h>
#include <zephyr/shell/shell.h>
#include <zephyr/sys/clock.h>

#include "clock.h"

LOG_MODULE_REGISTER(ebus_clock, LOG_LEVEL_INF);

#define ANSWER_TIMEOUT_MS 3000

/* The clock drifts by less than 0.1 s in this time */
#define SYNC_INTERVAL_S 3600

/* After an error, for example because Wi-Fi is not connected yet. Doubled each
 * time, to spare the public servers.
 */
#define RETRY_MIN_S 5
#define RETRY_MAX_S 600

/* uptime of the last answer in seconds, 0 if there was none yet */
static atomic_t synced_at;

/* Time minus uptime in milliseconds. Only changes when the clock is set, so a
 * telegram that is sent twice has the same time.
 */
static int64_t uptime_offset;
static struct k_spinlock uptime_offset_lock;

static K_THREAD_STACK_DEFINE(clock_stack, 3072);
static struct k_thread clock_thread;

static int64_t now_ms(void)
{
	struct timespec now;

	(void)sys_clock_gettime(SYS_CLOCK_REALTIME, &now);

	return (int64_t)now.tv_sec * MSEC_PER_SEC + now.tv_nsec / NSEC_PER_MSEC;
}

bool clock_from_uptime(int64_t uptime, int64_t *time)
{
	if (atomic_get(&synced_at) == 0) {
		return false;
	}

	K_SPINLOCK(&uptime_offset_lock) {
		*time = uptime + uptime_offset;
	}

	return true;
}

static int sync_clock(void)
{
	struct sntp_time answer;
	struct timespec now;
	int64_t before;
	int64_t offset;
	int ret;

	ret = sntp_simple(CONFIG_EBUS_INSERTER_NTP_SERVER, ANSWER_TIMEOUT_MS, &answer);
	if (ret != 0) {
		return ret;
	}

	before = now_ms();
	now.tv_sec = answer.seconds;
	now.tv_nsec = ((uint64_t)answer.fraction * NSEC_PER_SEC) >> 32;

	ret = sys_clock_settime(SYS_CLOCK_REALTIME, &now);
	if (ret != 0) {
		return ret;
	}

	offset = now_ms() - k_uptime_get();
	K_SPINLOCK(&uptime_offset_lock) {
		uptime_offset = offset;
	}

	if (atomic_set(&synced_at, MAX(1, k_uptime_seconds())) == 0) {
		LOG_INF("clock set");
	} else {
		LOG_INF("clock corrected by %lld ms", (long long)(now_ms() - before));
	}

	return 0;
}

static void clock_thread_main(void *p1, void *p2, void *p3)
{
	int retry = RETRY_MIN_S;

	ARG_UNUSED(p1);
	ARG_UNUSED(p2);
	ARG_UNUSED(p3);

	while (true) {
		int ret = sync_clock();

		if (ret == 0) {
			retry = RETRY_MIN_S;
			k_sleep(K_SECONDS(SYNC_INTERVAL_S));
			continue;
		}

		LOG_WRN("no answer from the time server: %d, next try in %d s", ret, retry);
		k_sleep(K_SECONDS(retry));
		retry = MIN(retry * 2, RETRY_MAX_S);
	}
}

void clock_start(void)
{
	k_thread_create(&clock_thread, clock_stack, K_THREAD_STACK_SIZEOF(clock_stack),
			clock_thread_main, NULL, NULL, NULL, K_LOWEST_APPLICATION_THREAD_PRIO, 0,
			K_NO_WAIT);
	k_thread_name_set(&clock_thread, "ebus_clock");
}

static int cmd_time(const struct shell *sh, size_t argc, char **argv)
{
	int64_t now = now_ms();
	time_t seconds = now / MSEC_PER_SEC;
	atomic_val_t last = atomic_get(&synced_at);
	struct tm utc;

	ARG_UNUSED(argc);
	ARG_UNUSED(argv);

	if (last == 0) {
		shell_print(sh, "not set");
		return 0;
	}

	gmtime_r(&seconds, &utc);
	shell_print(sh, "%04d-%02d-%02d %02d:%02d:%02d.%03d UTC, set %u s ago", utc.tm_year + 1900,
		    utc.tm_mon + 1, utc.tm_mday, utc.tm_hour, utc.tm_min, utc.tm_sec,
		    (int)(now % MSEC_PER_SEC), k_uptime_seconds() - (uint32_t)last);

	return 0;
}

SHELL_SUBCMD_ADD((ebus), time, NULL, "Show the time", cmd_time, 1, 0);
