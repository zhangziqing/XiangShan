# LoadQueueReplay storage organization

The behavioral reference is the original `LoadQueueReplay.scala` at
`f023f9ded21d67cc31f86fb3af8330a3b5d1a1c6`. The rewrite changes the storage access
boundary and preserves its cycle behavior, including the original topdown
LQ-indexed cause lookup.

## State correspondence

One `Storage[LoadQueueReplayEntry]` owns each physical replay slot. All fields use
the original Chisel types, widths and unsigned bit patterns.

| Entry member | Original registers | Reset |
| --- | --- | --- |
| `info.uop`, `info.vecReplay` | `uop`, `vecReplay` | Unreset |
| `info.debugVaddr` | `debug_vaddr` | Zero |
| `info.cause` | `cause` | Zero |
| `info.replayCarry` | `replayCarryReg` | Way mask zero, valid false |
| Other `info` flags | `replacementUpdated`, `missDbUpdated`, `dataInLastBeatReg` | False |
| `status` | `allocated`, `scheduled`, `blocking`, `strict` | False |
| `blockSqIdx` | `blockSqIdx` | Unreset |
| `missMSHRId`, `tlbHintId` | Corresponding ID registers | Zero |

The nested `info` and `status` members group fields installed under one enqueue
guard. They are parts of the same storage entry, not separate tables. Conditional
ID/dependency writes remain field writes; no read-modify-write reconstructs an
entry, and no second copy of the uop keys is stored.

`LqVAddrModule` remains an independent banked memory with the original
`numWDelay = 2` and read-stage enables. FreeList ownership, AgeDetector state,
pipeline registers, cooldown counters and output arbitration remain outside
entry storage.

## Access and cycle contract

- One `update` computes ordinary blocking transitions and the later L2 hint
  override. Each cause falls back to the old blocking bit, in the original
  MA/TM/FF/DM/RAR/RAW/MF assignment order. This is not an OR of ready causes.
- One scheduling `foreach` returns six bits per entry: allocation, high/low
  priority, hint selection, oldest-pointer match and the following-pointer match.
  Allocation checks and occupancy/performance counters reuse those results.
- Each S1 lane reads its selected entry once. Its cancellation logic and original
  S2 register enables reuse that read; no writes forward into the read.
- Each accepted enqueue writes `info` and `status` once, plus independently
  guarded TLB ID, MSHR ID and dependency-pointer fields. FF retains priority over
  MA for the shared dependency pointer. Refill-history registers retain their
  original enqueue/cause sampling scopes.
- Scheduling uses encoded indices. AgeDetector masks and allocation/free masks
  remain sets. A single scheduled-field write replaces per-slot write expansion.
- Enqueue ports retain source order, with each port's return handling immediately
  after that port's enqueue. Redirect release is last. Its CAM write and free
  mask use the same old-state predicate, even with concurrent retry or slot reuse.
- Vector-feedback assertions use `camAny`. The topdown `foreach` returns only
  match and ROB/LQ keys; the existing comparison tree and cause-read index remain.
- Partial initialization preserves field reset coverage, including ordinary
  writes to unreset fields during reset. All state commits on the original clock.

The acceptance boundary is cycle correspondence of the original module's outputs,
entry state after defined writes/reset, free masks and registered replay stages
under the original legal-input constraints. Four-state and whole-core equivalence
require separate verification.

## Backend follow-up

This organization targets the Storage contract and its register implementation.
The current software backend's 64-bit entry/function limits do not define entry
boundaries. It needs wide entry/read/write/reset support and explicit runtime
arguments for the `update` and `foreach` callbacks used here. Capture must preserve
old-state reads, ordered field writes and reset coverage. No software-backend
execution or performance improvement is implied by the source refactor.

## Register-backend validation

`mill -i xiangshan.compile` passed. A local assertion-enabled miter against the
frozen original RTL passed 63,832 cycles across 24/72 entries, direct/arbiter
outputs and cooldown thresholds 2/12. It compared resettable entry state, written
uop/vector/dependency contents, debug state/outputs, free masks, replay-stage
selection, handshakes and valid replay payloads. Cases covered all eleven causes,
multiple simultaneous causes, shared-MSHR hints, retries, conditional ID
retention, inactive enqueue lanes, return/retry conflicts in both port orders,
redirects, resets, pointer wrap and slot reuse.

Checks used Scala 2.13.15, Chisel 6.7.0, firtool 1.62.1, Verilator 5.052 and Java
21. Verification sources and generated artifacts remain local and untracked.
CoSim execution, synthesis area, performance measurement and formal equivalence
were not run.
