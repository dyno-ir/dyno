add_executable(dynomite-npn dynomite-npn.cpp)
target_link_libraries(dynomite-npn PRIVATE coreSupport)

add_executable(dynomite dynomite.cpp)

target_link_libraries(dynomite PRIVATE core npnLib)

add_test(
    NAME dynomite_sat
    COMMAND dynomite "${CMAKE_SOURCE_DIR}/test/tools/dynomite/sat.dyno"
)

add_test(
    NAME dynomite_add_lec
    COMMAND dynomite "${CMAKE_SOURCE_DIR}/test/tools/dynomite/add_lec.dyno"
)
