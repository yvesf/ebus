/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Firmware update over SSH: ssh <adapter> update < zephyr.signed.bin
 *
 * The image goes to the second slot. After a restart MCUboot checks its
 * signature and swaps the slots. It swaps them back on the next restart, unless
 * the new firmware has been confirmed with "mcuboot confirm".
 */

#include <errno.h>
#include <stdarg.h>
#include <string.h>

#include <zephyr/dfu/flash_img.h>
#include <zephyr/dfu/mcuboot.h>
#include <zephyr/kernel.h>
#include <zephyr/logging/log.h>
#include <zephyr/net/ssh/server.h>
#include <zephyr/shell/shell_ssh.h>
#include <zephyr/storage/flash_map.h>
#include <zephyr/sys/byteorder.h>
#include <zephyr/sys/printk.h>
#include <zephyr/sys/reboot.h>

#include "update.h"

LOG_MODULE_REGISTER(ebus_update, LOG_LEVEL_INF);

#define COMMAND "update"

#define RUNNING_SLOT PARTITION_ID(slot0_partition)
#define UPDATE_SLOT  PARTITION_ID(slot1_partition)

/* MCUboot keeps its state at the end of the slot. An image must not reach that far,
 * it could otherwise request its own installation.
 */
BUILD_ASSERT(CONFIG_MCUBOOT_UPDATE_FOOTER_SIZE > 0);
#define IMAGE_SIZE_MAX                                                                             \
	(PARTITION_SIZE(slot1_partition) - boot_get_image_start_offset(UPDATE_SLOT) -              \
	 CONFIG_MCUBOOT_UPDATE_FOOTER_SIZE)

/* Give up when the client sends nothing for this long */
#define DATA_TIMEOUT K_SECONDS(30)

/* MCUboot image format, see bootutil/image.h */
#define IMAGE_MAGIC       0x96f3b83d
#define IMAGE_HEADER_SIZE 32
#define TLV_INFO_MAGIC    0x6907
#define TLV_KEY_HASH      0x01
#define KEY_HASH_SIZE     32

/* The channel belongs to the thread of the SSH server, which can close it at any
 * time. So it is only used with the lock held.
 */
static struct {
	struct ssh_channel *channel;
	bool busy;
	bool end_of_data;
} upload;

static K_MUTEX_DEFINE(upload_lock);
static K_SEM_DEFINE(upload_started, 0, 1);
static K_SEM_DEFINE(upload_event, 0, 1);

/* Called in the thread of the SSH server */
static int on_command(struct ssh_channel *channel, const struct ssh_channel_event *event,
		      void *user_data)
{
	int ret = 0;

	ARG_UNUSED(user_data);

	k_mutex_lock(&upload_lock, K_FOREVER);

	if (event->type == SSH_CHANNEL_EVENT_REQUEST) {
		if (event->channel_request.command_len != strlen(COMMAND) ||
		    memcmp(event->channel_request.command, COMMAND, strlen(COMMAND)) != 0) {
			LOG_WRN("unknown SSH command");
			ret = -ENOENT;
		} else if (upload.busy) {
			LOG_WRN("another update is running");
			ret = -EBUSY;
		} else {
			upload.channel = channel;
			upload.busy = true;
			upload.end_of_data = false;
			k_sem_give(&upload_started);
		}
	} else if (channel == upload.channel) {
		if (event->type == SSH_CHANNEL_EVENT_EOF) {
			upload.end_of_data = true;
		} else if (event->type == SSH_CHANNEL_EVENT_CLOSED) {
			upload.channel = NULL;
		}
		k_sem_give(&upload_event);
	}

	k_mutex_unlock(&upload_lock);

	return ret;
}

/* Fill the buffer. Returns less than its size at the end of the data only. */
static int receive(uint8_t *buf, size_t size)
{
	size_t len = 0;

	while (len < size) {
		bool end_of_data;
		int ret;

		k_mutex_lock(&upload_lock, K_FOREVER);
		end_of_data = upload.end_of_data;
		ret = upload.channel == NULL ? -ECONNRESET
					     : ssh_channel_read(upload.channel, &buf[len], size - len);
		k_mutex_unlock(&upload_lock);

		if (ret < 0) {
			return ret;
		}

		len += ret;
		if (ret == 0) {
			if (end_of_data) {
				break;
			}
			if (k_sem_take(&upload_event, DATA_TIMEOUT) != 0) {
				return -ETIMEDOUT;
			}
		}
	}

	return len;
}

/* Show a message in the log and to the client */
static void __printf_like(1, 2) report(const char *fmt, ...)
{
	char text[128];
	va_list args;

	va_start(args, fmt);
	vsnprintk(text, sizeof(text) - 1, fmt, args);
	va_end(args);

	LOG_INF("%s", text);
	strcat(text, "\n");

	k_mutex_lock(&upload_lock, K_FOREVER);
	if (upload.channel != NULL) {
		(void)ssh_channel_write(upload.channel, text, strlen(text));
	}
	k_mutex_unlock(&upload_lock);
}

static void finish(uint32_t exit_status)
{
	k_mutex_lock(&upload_lock, K_FOREVER);
	if (upload.channel != NULL) {
		(void)ssh_channel_exit_status(upload.channel, exit_status);
		(void)ssh_channel_close(upload.channel);
		upload.channel = NULL;
	}
	upload.busy = false;
	k_mutex_unlock(&upload_lock);
}

/* Position of the unprotected TLVs, which follow the image. */
static uint32_t tlv_offset(const uint8_t header[IMAGE_HEADER_SIZE])
{
	return sys_get_le16(&header[8]) + sys_get_le16(&header[10]) + sys_get_le32(&header[12]);
}

/* Get the size of the image in a slot and the hash of the key it is signed with */
static int read_image_info(uint8_t slot, uint32_t *size, uint8_t key_hash[KEY_HASH_SIZE])
{
	const struct flash_area *area;
	uint8_t header[IMAGE_HEADER_SIZE];
	uint8_t tlv[4];
	size_t start = boot_get_image_start_offset(slot);
	uint32_t pos;
	int ret;

	ret = flash_area_open(slot, &area);
	if (ret < 0) {
		return ret;
	}

	ret = flash_area_read(area, start, header, sizeof(header));
	if (ret < 0) {
		goto out;
	}

	pos = tlv_offset(header);
	ret = flash_area_read(area, start + pos, tlv, sizeof(tlv));
	if (ret < 0) {
		goto out;
	}
	if (sys_get_le32(header) != IMAGE_MAGIC || sys_get_le16(tlv) != TLV_INFO_MAGIC) {
		ret = -EBADMSG;
		goto out;
	}

	*size = pos + sys_get_le16(&tlv[2]);

	ret = -ENOENT;
	for (pos += sizeof(tlv); pos + sizeof(tlv) <= *size;
	     pos += sizeof(tlv) + sys_get_le16(&tlv[2])) {
		if (flash_area_read(area, start + pos, tlv, sizeof(tlv)) < 0) {
			ret = -EIO;
			break;
		}
		if (sys_get_le16(tlv) == TLV_KEY_HASH &&
		    sys_get_le16(&tlv[2]) == KEY_HASH_SIZE) {
			ret = flash_area_read(area, start + pos + sizeof(tlv), key_hash,
					      KEY_HASH_SIZE);
			break;
		}
	}

out:
	flash_area_close(area);
	return ret;
}

/* MCUboot does the real check. This one finds mistakes before the restart. */
static bool is_usable(uint32_t received)
{
	uint8_t running_key[KEY_HASH_SIZE];
	uint8_t new_key[KEY_HASH_SIZE];
	uint32_t size;
	int ret;

	ret = read_image_info(UPDATE_SLOT, &size, new_key);
	if (ret == -EBADMSG || (ret == 0 && size != received)) {
		report("The image is incomplete");
		return false;
	}
	if (ret == -ENOENT) {
		report("The image is not signed");
		return false;
	}
	if (ret < 0) {
		report("Cannot read the image: %d", ret);
		return false;
	}

	if (read_image_info(RUNNING_SLOT, &size, running_key) == 0 &&
	    memcmp(running_key, new_key, KEY_HASH_SIZE) != 0) {
		report("The image is signed with a different key");
		return false;
	}

	return true;
}

static bool store_image(void)
{
	static struct flash_img_context flash;
	/* takes all that the client may send at once, so that it waits less often */
	static uint8_t buf[CONFIG_SSH_CHANNEL_BUF_SIZE];
	uint32_t received = 0;
	int len;
	int ret;

	if (!boot_is_img_confirmed()) {
		/* the second slot holds the previous firmware, do not lose it */
		report("The running firmware is not confirmed, run \"mcuboot confirm\" first");
		return false;
	}

	len = receive(buf, sizeof(buf));
	if (len >= 0 && (len < IMAGE_HEADER_SIZE || sys_get_le32(buf) != IMAGE_MAGIC)) {
		report("This is not a signed image, use zephyr.signed.bin");
		return false;
	}

	if (len > 0) {
		ret = flash_img_init_id(&flash, UPDATE_SLOT);
		if (ret < 0) {
			report("Cannot open the update slot: %d", ret);
			return false;
		}
	}

	while (len > 0) {
		received += len;
		if (received > IMAGE_SIZE_MAX) {
			report("The image is too large");
			return false;
		}

		/* the buffer is full except at the end */
		ret = flash_img_buffered_write(&flash, buf, len, len < sizeof(buf));
		if (ret < 0) {
			report("Cannot write to flash: %d", ret);
			return false;
		}
		if (len < sizeof(buf)) {
			break;
		}

		len = receive(buf, sizeof(buf));
		if (len == 0) {
			ret = flash_img_buffered_write(&flash, buf, 0, true);
			if (ret < 0) {
				report("Cannot write to flash: %d", ret);
				return false;
			}
		}
	}

	if (len < 0) {
		report("Transfer stopped after %u bytes: %d", received, len);
		return false;
	}

	if (!is_usable(received)) {
		return false;
	}

	ret = boot_request_upgrade(BOOT_UPGRADE_TEST);
	if (ret < 0) {
		report("Cannot select the new firmware: %d", ret);
		return false;
	}

	report("Stored %u bytes, restarting", received);
	return true;
}

static void update_thread_main(void *p1, void *p2, void *p3)
{
	ARG_UNUSED(p1);
	ARG_UNUSED(p2);
	ARG_UNUSED(p3);

	while (true) {
		k_sem_take(&upload_started, K_FOREVER);
		LOG_INF("receiving new firmware");

		if (store_image()) {
			finish(0);
			/* let the SSH server send the reply */
			k_sleep(K_SECONDS(2));
			sys_reboot(SYS_REBOOT_COLD);
		}

		finish(1);
	}
}

/* below the priority of the SSH server */
K_THREAD_DEFINE(ebus_update, 4096, update_thread_main, NULL, NULL, NULL, 8, 0, 0);

static void on_confirm_timeout(struct k_work *work)
{
	ARG_UNUSED(work);

	if (!boot_is_img_confirmed()) {
		LOG_ERR("firmware not confirmed, going back to the previous one");
		k_sleep(K_SECONDS(1));
		sys_reboot(SYS_REBOOT_COLD);
	}
}

static K_WORK_DELAYABLE_DEFINE(confirm_timeout, on_confirm_timeout);

void update_start(void)
{
	if (!boot_is_img_confirmed()) {
		LOG_WRN("new firmware: run \"mcuboot confirm\" within %d s to keep it",
			CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT);
		k_work_schedule(&confirm_timeout, K_SECONDS(CONFIG_EBUS_INSERTER_CONFIRM_TIMEOUT));
	}

	shell_sshd_set_exec_callback(on_command, NULL);
}
