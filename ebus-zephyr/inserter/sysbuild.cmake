# SPDX-License-Identifier: Apache-2.0

if(SB_CONFIG_BOOTLOADER_MCUBOOT AND NOT EXISTS "${SB_CONFIG_BOOT_SIGNATURE_KEY_FILE}")
  message(FATAL_ERROR
    "No signing key at '${SB_CONFIG_BOOT_SIGNATURE_KEY_FILE}'. "
    "Section 'Signing key' in ${CMAKE_CURRENT_LIST_DIR}/README.md shows how to create it."
  )
endif()
