add_library(coreSupport STATIC
    support/ErrorRecovery.cpp
    support/ANSITerminal.cpp
    support/Timer.cpp
)
target_include_directories(coreSupport PUBLIC
    ${CMAKE_CURRENT_SOURCE_DIR}/../include
)
target_compile_features(coreSupport PUBLIC cxx_std_23)

# split libs at some point
add_library(core STATIC
    hw/HWPrinter.cpp
    hw/passes/InstCombine.cpp
    hw/passes/HWDialectPasses_0.cpp
    hw/passes/HWDialectPasses_1.cpp
    hw/passes/HWDialectPasses_2.cpp
    hw/passes/HWDialectPasses_3.cpp
    dyno/ErrorRecovery.cpp
    support/TruthTable.cpp
    dsl/DSLParser.cpp
    dsl/DSLPrinter.cpp
    dsl/passes/Elaborate.cpp
    dsl/DSLEval.cpp
    dsl/DSLTypeAnalysis.cpp
    dynomite/SAT.cpp
    dynomite/passes/SATSolver.cpp
)

add_library(hw STATIC
    hw/HWPrinter.cpp
)

target_compile_features(core PUBLIC cxx_std_23)
target_link_libraries(core PUBLIC coreSupport)
target_link_libraries(hw PUBLIC core)

set(NPNLIB_INC_DIR ${CMAKE_CURRENT_BINARY_DIR}/include)
set(NPNLIB_INC ${NPNLIB_INC_DIR}/logic/NPNLib.inc)
add_custom_command(
    OUTPUT ${NPNLIB_INC}
    COMMAND ${CMAKE_COMMAND} -E make_directory ${NPNLIB_INC_DIR}/logic
    COMMAND dynomite-npn ${NPNLIB_INC}
    DEPENDS dynomite-npn
    COMMENT "Generating NPNLib.inc"
)

add_library(npnLib STATIC
    logic/NPNLib.cpp
    ${NPNLIB_INC}
)
target_include_directories(npnLib PRIVATE ${NPNLIB_INC_DIR})
target_link_libraries(npnLib PUBLIC coreSupport)
