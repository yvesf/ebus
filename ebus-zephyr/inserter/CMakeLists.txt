# SPDX-License-Identifier: Apache-2.0

cmake_minimum_required(VERSION 3.20.0)

find_package(Zephyr REQUIRED HINTS $ENV{ZEPHYR_BASE})
project(ebus_inserter)

# Without this, the commit in the version is not updated in an existing build
find_package(Git QUIET)
execute_process(
  COMMAND ${GIT_EXECUTABLE} rev-parse --absolute-git-dir
  WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}
  OUTPUT_VARIABLE git_dir
  OUTPUT_STRIP_TRAILING_WHITESPACE
  ERROR_QUIET
)
if(EXISTS "${git_dir}/index")
  set_property(TARGET app_version_h PROPERTY APP_VERSION_DEPENDS ${git_dir}/index)
endif()

target_sources(app PRIVATE src/main.c src/commands.c)
target_sources_ifdef(CONFIG_NETWORKING app PRIVATE src/network.c)
target_sources_ifdef(CONFIG_WIFI app PRIVATE src/wifi.c)
target_sources_ifdef(CONFIG_SSH_SERVER app PRIVATE src/ssh.c)
target_sources_ifdef(CONFIG_EBUS_INSERTER_TRIAL app PRIVATE src/trial.c)
target_sources_ifdef(CONFIG_EBUS_INSERTER_UPDATE app PRIVATE src/update.c)
target_sources_ifdef(CONFIG_EBUS_INSERTER_INFLUX app PRIVATE src/influx.c src/queue.c)
target_sources_ifdef(CONFIG_SNTP app PRIVATE src/clock.c)
target_include_directories(app PRIVATE ${ZEPHYR_BASE}/subsys/net/lib/ssh)

# The eBUS decoder, a static library written in Rust

if(CONFIG_RISCV AND NOT CONFIG_64BIT)
  set(RUST_TARGET riscv32imac-unknown-none-elf)
elseif(CONFIG_ARCH_POSIX AND CONFIG_64BIT)
  set(RUST_TARGET x86_64-unknown-linux-gnu)
else()
  message(FATAL_ERROR "No Rust target known for ${BOARD}${BOARD_QUALIFIERS}")
endif()

find_program(CARGO cargo HINTS $ENV{HOME}/.cargo/bin REQUIRED)
set(RUST_TARGET_DIR ${CMAKE_CURRENT_BINARY_DIR}/rust)
set(EBUS_FFI_LIB ${RUST_TARGET_DIR}/${RUST_TARGET}/release/libebus_ffi.a)

# Runs on every build, cargo finds out itself whether anything has changed
add_custom_target(ebus_ffi_cargo
  COMMAND ${CARGO} build --release --locked
    --manifest-path ${CMAKE_CURRENT_SOURCE_DIR}/rust/Cargo.toml
    --target ${RUST_TARGET}
    --target-dir ${RUST_TARGET_DIR}
  BYPRODUCTS ${EBUS_FFI_LIB}
  USES_TERMINAL
  COMMENT "Building ebus-ffi for ${RUST_TARGET}"
)

add_library(ebus_ffi STATIC IMPORTED GLOBAL)
set_target_properties(ebus_ffi PROPERTIES IMPORTED_LOCATION ${EBUS_FFI_LIB})
add_dependencies(ebus_ffi ebus_ffi_cargo)
target_link_libraries(app PRIVATE ebus_ffi)
