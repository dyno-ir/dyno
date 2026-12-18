add_executable(dynomite-npn dynomite-npn.cpp)
target_link_libraries(dynomite-npn PRIVATE coreSupport)

add_executable(dynomite dynomite.cpp)

target_link_libraries(dynomite PRIVATE core npnLib)
