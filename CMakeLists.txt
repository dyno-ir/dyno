cmake_minimum_required(VERSION 3.13)

project(dyno VERSION 0.1 LANGUAGES C CXX)

if(CMAKE_PROJECT_NAME STREQUAL PROJECT_NAME)
  set(CMAKE_CXX_EXTENSIONS OFF)
  set(CMAKE_EXPORT_COMPILE_COMMANDS ON)
  set(CMAKE_CXX_STANDARD 23)
  set(CMAKE_C_STANDARD 11)
  include(CTest)

  add_compile_options(-Wall -Wextra -Wno-unused-variable -Wno-unused-parameter -Wno-unused-function -fno-rtti -Wno-invalid-offsetof)

  add_compile_definitions($<$<CONFIG:Debug>:DYNO_ENABLE_DEBUG=1>)
  add_compile_definitions($<$<CONFIG:RelWithDebInfo>:DYNO_ENABLE_DEBUG=1>)
  add_compile_options($<$<CONFIG:Debug>:-fsanitize=address>)
  add_link_options($<$<CONFIG:Debug>:-fsanitize=address>)

  if(CMAKE_BUILD_TYPE STREQUAL "Debug")
    file(CREATE_LINK
      ${CMAKE_BINARY_DIR}/compile_commands.json
      ${CMAKE_SOURCE_DIR}/compile_commands.json
      SYMBOLIC)
  endif()
endif()

find_package(PkgConfig REQUIRED)

add_subdirectory(lib)
add_subdirectory(tools)

# tests
enable_testing()
add_test(
    NAME run_dyno_test
    COMMAND dyno-sv test "${CMAKE_SOURCE_DIR}/tools/dyno-opt/dyno-ir/flow.dyno" "${CMAKE_SOURCE_DIR}/tools/dyno-test/dyno-ir/test.dyno"
)


# self-contained hw sim tests
if(NOT CMAKE_BUILD_TYPE STREQUAL "Debug")
    add_test(
        NAME dyno_sv_sim_penc
        COMMAND ${CMAKE_COMMAND} -E env
            "CXX=${CMAKE_CXX_COMPILER}"
            "CXXFLAGS=${CMAKE_CXX_FLAGS}"
            "LDFLAGS=${CMAKE_EXE_LINKER_FLAGS}"
            "DYNO_ROOT=${CMAKE_SOURCE_DIR}"
            "BUILD=${CMAKE_BINARY_DIR}"
            make -C "${CMAKE_SOURCE_DIR}/test/tools/dyno-sv/sim/penc" run
    )
endif()

set(DYNO_SV_TEST_DIR "${CMAKE_SOURCE_DIR}/test/dyno-sv-test")
if(EXISTS "${DYNO_SV_TEST_DIR}/CMakeLists.txt")
    set(DYNO_SV_TEST_MISSING "")
    if(EXISTS "${DYNO_SV_TEST_DIR}/.gitmodules")
        file(STRINGS "${DYNO_SV_TEST_DIR}/.gitmodules" DYNO_SV_TEST_PATHS
             REGEX "^[ \t]*path[ \t]*=")
        foreach(line ${DYNO_SV_TEST_PATHS})
            string(REGEX REPLACE "^[ \t]*path[ \t]*=[ \t]*" "" path "${line}")
            string(STRIP "${path}" path)
            if(NOT EXISTS "${DYNO_SV_TEST_DIR}/${path}/.git")
                list(APPEND DYNO_SV_TEST_MISSING "${path}")
            endif()
        endforeach()
    endif()
    if(DYNO_SV_TEST_MISSING)
        message(STATUS "Skipping dyno-sv-test, missing submodules: ${DYNO_SV_TEST_MISSING}")
    else()
        add_subdirectory("${DYNO_SV_TEST_DIR}" "${CMAKE_BINARY_DIR}/dyno-sv-test")
    endif()
endif()

set_tests_properties(run_dyno_test PROPERTIES
    WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}"
)
