/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * eBUS parser and decoder, implemented in ../rust. Not thread-safe: call all
 * functions from the same thread.
 */

#ifndef EBUS_H
#define EBUS_H

#include <stddef.h>
#include <stdint.h>

#define EBUS_SYN 0xaa

/* results of ebus_push() */
#define EBUS_NONE     0  /* telegram not complete yet */
#define EBUS_FRAME    1  /* data and len are set */
#define EBUS_OVERFLOW -1 /* telegram too long, discarded */

/* results of ebus_decode() */
#define EBUS_DECODED 0 /* text has the decoded fields */
#define EBUS_UNKNOWN 1 /* no definition in ebus.xml, text has the raw telegram */
#define EBUS_INVALID 2 /* not a valid telegram, text has the reason */

/*
 * Adds a byte received from the bus. At the end of a telegram it returns
 * EBUS_FRAME and the raw bytes between the two SYNs, valid until the next call.
 */
int ebus_push(uint8_t byte, const uint8_t **data, size_t *len);

/*
 * Checks and decodes a raw telegram into NUL-terminated text, which is cut off
 * if it does not fit. size must not be 0.
 */
int ebus_decode(const uint8_t *data, size_t len, char *text, size_t size);

#endif
