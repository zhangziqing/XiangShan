# Storage function C++ backend contract

Storage captures a callback once as a clockless FIRRTL module. Its arguments and
result are packed scalar ports. The compiler implements only the supported pure
combinational subset; Storage iteration, reads, writes, reset and publication
remain in the software runtime.

## Compiler interface

The backend is developed in `zhangziqing/circt` from the `firtool-1.62.1` baseline:
CIRCT commit `ba60dced20cae0ff5e9553bf5f530853c9534995`, with LLVM gitlink
`3dbac2c007c114a720300d2a4d79abe9ca1351e7`.
The verified exporter revision is
`41ecfa8a5c8f49e93b477e8c974afe5487cc886a`, reporting
`CIRCT firtool-1.62.1-4-g41ecfa8`. The acceptance executable has SHA-256
`038a8e8a87d498d74e503735eac87c44ef98157d3e40671c82def27ea9243bf1`;
rebuilds may have different binary hashes and must record their own provenance.
Set `INTENTION_FUNCTION_FIRTOOL` to the patched
executable. Without this override, the existing Chisel firtool resolver selects
the executable. A stock binary without the C++ output mode fails explicitly.
The executable must report `CIRCT firtool-1.62.1` in `--version`; a development
suffix is accepted. Record the exact CIRCT and LLVM commits in build reports.

The invocation is:

```sh
"$INTENTION_FUNCTION_FIRTOOL" -format=fir --emit-cpp --disable-all-randomization \
  < function-0.chirrtl.fir > function_0.hpp
```

The compiler reads one captured module from standard input and writes a
self-contained C++17 header to standard output. Diagnostics go to standard
error. The header defines a `static inline std::uint64_t` function named after
the FIRRTL module, with `std::uint64_t` parameters in input-port order and one
`std::uint64_t` result. Initially every external port has width 1 through 64.
Intermediate widths, signed interpretation, truncation, overflow and shift
boundaries are the compiler's responsibility and must preserve FIRRTL semantics.

Multiple generated headers must coexist in one translation unit. Shared helpers
need guards or distinct names. Generated functions have no mutable model state,
simulator context, clocks, memories, external signal references or capacity-based
replication. Unsupported patterns fail with source and type information instead
of falling back to another execution backend.

## Artifacts and calls

Each function keeps its original `function-<id>.chirrtl.fir` and produces
`storage_functions/function_<id>.hpp`. The generated `storage_functions.hpp`
includes these bodies and exposes the stable `intention_function_<id>` entry
points, masking every packed input and result to its declared width.
`storage_dpi.cpp` includes this header directly. Legacy model sources, callback
SV, `.inc` files and standalone function JSON are removed when regenerating.
Historical Storage descriptors may still contain a `systemVerilog` field; replay
uses their CHIRRTL instead.

RTL enters the software Storage model through DPI. Software traversal calls the
generated functions directly for each committed entry. Predicates and transforms
read `current`; ordered writes merge into `next`, and reset retains its existing
field priority. The epoch publishes the new version after old-state consumers
sample. Replacing callback compilation does not change those cycle rules.

Hit-vector queries accumulate `ceil(entries / 64)` words with `camHitMask`.
Entry `i` maps to bit `i % 64` of word `i / 64`; unused bits in the final word
are zero. The generator assigns every word to its corresponding DPI output
after traversal, so the aggregate result can exceed 64 bits without per-entry
output selection or a fixed word-count limit.

`StorageDescriptorMain --emit <directory>` regenerates the executable artifacts.
`--check` recompiles functions and checks their headers, CHIRRTL and wrapper as
well as `storage_dpi.cpp`. Both operations need the same pinned C++ backend.
Compilation completes before existing function artifacts are replaced.

## Acceptance boundary

Caller verification can use fixed, handwritten C++ functions to test ABI masking,
DPI integration and Storage cycle behavior against RegStorage. Such fixtures do
not verify FIRRTL-to-C++ lowering. Compiler acceptance requires actual generated
functions, independent differential checks and the supported-subset diagnostics.

The complete LoadQueueRAR acceptance baseline is merged revision
`6641ad8ca2ae9441d707824eea5f7f90241e152d` on `review/queue-storage-base`.
The verified configuration has 72 RAR entries, three load lanes, ROB size 160,
LQ size 72, 48-bit physical addresses and eight write banks. Its six captured
functions compile through the actual C++ backend.

RegStorage RTL, the original scalar Verilator callbacks and generated C++
callbacks agree across two fixed 65,536-cycle traces, checking all request-ready,
response-valid, violation and full outputs before and after each clock edge.
The first four cycles of unspecified startup pipeline state are excluded from
each trace, leaving 131,064 checked cycles and 262,128 sampled output comparisons
per implementation. The traffic covers release, TSO, revoke, pointer wrap,
redirect/enqueue collisions, reset with active inputs and concurrent retirement
and allocation. This validates the complete standalone RAR under that
configuration and traffic; it does not establish whole-core equivalence.
