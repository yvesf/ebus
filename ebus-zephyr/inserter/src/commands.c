/*
 * SPDX-License-Identifier: Apache-2.0
 *
 * Shell commands of the app
 */

#include <zephyr/app_version.h>
#include <zephyr/logging/log.h>
#include <zephyr/shell/shell.h>
#include <zephyr/shell/shell_log_backend.h>

/* Zephyr starts the SSH shells with their log turned off, and its "log"
 * commands cannot turn it on. The log stops by itself when the session ends.
 */
static int cmd_log_on(const struct shell *sh, size_t argc, char **argv)
{
	ARG_UNUSED(argc);
	ARG_UNUSED(argv);

	if (sh->log_backend->control_block->state != SHELL_LOG_BACKEND_ENABLED) {
		z_shell_log_backend_enable(sh->log_backend, (void *)sh, LOG_LEVEL_DBG);
	}

	return 0;
}

static int cmd_log_off(const struct shell *sh, size_t argc, char **argv)
{
	ARG_UNUSED(argc);
	ARG_UNUSED(argv);

	if (sh->log_backend->control_block->state == SHELL_LOG_BACKEND_ENABLED) {
		z_shell_log_backend_disable(sh->log_backend);
	}

	return 0;
}

static int cmd_version(const struct shell *sh, size_t argc, char **argv)
{
	ARG_UNUSED(argc);
	ARG_UNUSED(argv);

	shell_print(sh, "%s %s", APP_VERSION_STRING, STRINGIFY(APP_BUILD_VERSION));

	return 0;
}

SHELL_STATIC_SUBCMD_SET_CREATE(log_commands,
	SHELL_CMD_ARG(on, NULL, "Show the log in this shell", cmd_log_on, 1, 0),
	SHELL_CMD_ARG(off, NULL, "Hide the log in this shell", cmd_log_off, 1, 0),
	SHELL_SUBCMD_SET_END
);

/* other files add their commands to it */
SHELL_SUBCMD_SET_CREATE(ebus_commands, (ebus));

SHELL_SUBCMD_ADD((ebus), log, &log_commands, "Log output of this shell", NULL, 0, 0);
SHELL_SUBCMD_ADD((ebus), version, NULL, "Show the firmware version", cmd_version, 1, 0);

SHELL_CMD_REGISTER(ebus, &ebus_commands, "eBUS inserter", NULL);
