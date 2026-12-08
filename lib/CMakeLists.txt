add_library(coreSupport INTERFACE)
target_include_directories(coreSupport INTERFACE
    ${CMAKE_CURRENT_SOURCE_DIR}/../include
)

# split libs at some point
add_library(core STATIC
    hw/HWPrinter.cpp
    hw/passes/InstCombine.cpp
    hw/passes/HWDialectPasses_0.cpp
    hw/passes/HWDialectPasses_1.cpp
    hw/passes/HWDialectPasses_2.cpp
    hw/passes/HWDialectPasses_3.cpp
    support/ErrorRecovery.cpp
    support/TruthTable.cpp
    support/ANSITerminal.cpp
    dsl/DSLParser.cpp
    dsl/DSLPrinter.cpp
    dsl/passes/Elaborate.cpp
    dsl/DSLEval.cpp
    dsl/DSLTypeAnalysis.cpp
)

add_library(hw STATIC
    hw/HWPrinter.cpp
)

target_compile_features(core PUBLIC cxx_std_23)
target_link_libraries(core PUBLIC coreSupport)
target_link_libraries(hw PUBLIC core)
