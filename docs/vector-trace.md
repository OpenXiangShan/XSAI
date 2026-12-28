# Vector execution trace

Select `PLDM_TRACE_TABLES=VecExecTrace` in a single-core PLDM trace build.
This includes the lifetime tables for fetch and retirement on the same CPU
clock. The three tables below may also be selected individually. With none
selected, the vector hooks elaborate no hardware.

Decode with the build's manifest and the normal PLDM decoder. Use raw rows
from a contiguous window. Group by (SN, UOP, ROBTAG, PDEST). SN identifies
the dynamic fetch, ROBTAG includes the wrap flag, and the physical destination
separates split operations that reuse UOP. Preserve retries and report
ambiguous keys. Restrict performance counts to committed instructions.
STAMP is a 32-bit CPU cycle, so use windows within a single wrap epoch.

| Table / SITE | Trigger | INFO bits, low to high |
|---|---|---|
| VecDispatch / Enqueue | IQ admission | 7:0 initial ready mask, 15:8 FU index, 20:16 integer / FP / vector / v0 / VL write enables, 21 memory |
| VecReady / Change | registered vs updated source state differs | 7:0 next ready mask, 15:8 WB matches, 23:16 IQ matches |
| VecPipe / Issue | OG0 request | 0 fire, 1 read conflict, 2 resource blocked (includes read), 3 cancel, 4 load cancel, 5 flush |
| VecPipe / Execute | execution or vector-memory input valid | 0 accepted, 1 busy and 2 any FU input handshake for compute only |
| VecPipe / Result | execution or memory output valid | 0 accepted |
| VecPipe / Writeback | ROB observes EXU writeback valid | unused |

VecDispatch SRC_i packs SrcType above the low ten physical-index bits.
For vector ALU operations the usual order is vs1, vs2, old vd, mask and VL.
Check the type, register file, older writer, lifetime and operand readiness
before attributing a dependency. Match masks are observations at the entry,
not proof of a winning wakeup. Delayed enqueue updates, cancellations and
old-vd suppression can also change readiness. ROB observation is distinct
from RF write and IQ wakeup. Memory handshakes delimit the backend interface,
not individual cache transactions. Do not sum overlapping micro-op latencies.

The scope is VF execution units and vector memory queues. An integer-side
broadcast (i2v) may appear only in PldmPosition. For writes to v0 the chain
can use the mask source (slot 3), while an ordinary vector destination can
use old vd (slot 2). Slot 4 addresses VL separately. Do not infer the register
file from the physical index alone.
