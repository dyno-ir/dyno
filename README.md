# Dyno-IR
Dyno-IR is a toolkit for building high performance compiler IRs with powerful generic infrastructure, but swappable core data structures. This is a monorepo for all Dyno-IR applications.

For the core ideas behind Dyno-IR, see the [IR design doc](docs/IRDesign.md).

## Building
```bash
git clone --recursive git@github.com:dyno-ir/dyno.git
# Debug configuration
cmake --preset debug
cmake --build build.debug
# Release configuration
cmake --preset release
cmake --build build.release
```
We currently only test with `clang` + `libc++`, errors might occur with other toolchains.

# Dyno-SV
Dyno-SV is a Dyno-IR based SystemVerilog synthesis tool. [Try it in Dyno Explorer here!](https://dyno-ir.github.io/dyno-explorer/) For a synthesis pipeline walkthrough by example see [here](docs/Dyno-SV_Example_Compilation.md).

## Publications
- ORConf25: [Dyno-SV: An IR-Driven Open Source RTL Synthesis Tool](https://www.youtube.com/watch?v=H-sggJKpQWE)
- ORConf26: [Dyno-SV Open Synthesis Tool: One Year Later](https://youtu.be/Rh3tgvVylhc)
