package xiangshan.evu

import chisel3._
import chisel3.util._

/** Up to 64 logical bytes; the HBL2-facing instance always carries a full aligned line. */
class EvuLineMemoryRequest(p: EvuParams) extends Bundle {
  val jobId = UInt(log2Ceil(p.commandDepth).W)
  val epoch = UInt(2.W)
  val addr = UInt(64.W)
  val data = UInt(512.W)
  val mask = UInt(64.W)
  // Unmasked bytes are already preserved by a coalescer-owned line Get.
  val fullLineData = Bool()
  val bytes = UInt(7.W)
  val write = Bool()
  val tag = UInt(p.memoryTagWidth.W)
}

class EvuLineMemoryResponse(p: EvuParams) extends Bundle {
  val data = UInt(512.W)
  val error = Bool()
  val fault = UInt(4.W)
  val tag = UInt(p.memoryTagWidth.W)
}

class EvuLineMemoryIO(p: EvuParams) extends Bundle {
  val req = Decoupled(new EvuLineMemoryRequest(p))
  val resp = Flipped(Decoupled(new EvuLineMemoryResponse(p)))
}

/**
  * Converts EVU accesses into HBL2's 64-byte Get/PutFullData transactions.
  * Each source remains owned through the final client response. Different
  * sources can run concurrently, except overlapping accesses involving a
  * store: those are serialized for the entire read/merge/write sequence.
  * Partial stores require exclusive software ownership of the destination
  * lines against CPU/CUTE writers; the external read/modify/write is not atomic.
  */
class EvuHbl2LineAdapter(p: EvuParams, alignedOnly: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val client = Flipped(new EvuLineMemoryIO(p))
    val memory = new EvuLineMemoryIO(p)
    val flush = Input(Bool())
    val busy = Output(Bool())
    val partialWrite = Output(Bool())
  })

  private val n = p.maxMemOutstanding
  val idle :: readReq :: readWait :: writeReq :: writeWait :: respond :: Nil = Enum(6)
  val states = RegInit(VecInit.fill(n)(idle))
  val addresses = Reg(Vec(n, UInt(64.W)))
  val writes = Reg(Vec(n, Bool()))
  val second = if (alignedOnly) VecInit.fill(n)(false.B) else RegInit(VecInit.fill(n)(false.B))
  val crosses = if (alignedOnly) VecInit.fill(n)(false.B) else Reg(Vec(n, Bool()))
  val dropped = RegInit(VecInit.fill(n)(false.B))
  val lineData = Reg(Vec(n, UInt(512.W)))
  val errors = Reg(Vec(n, Bool()))
  val faults = Reg(Vec(n, chiselTypeOf(io.client.resp.bits.fault)))
  val incoming = io.client.req.bits
  val incomingBase = incoming.addr & ~63.U(64.W)
  val incomingCrosses = if (alignedOnly) false.B else (incoming.addr(5, 0) +& incoming.bytes) > 64.U
  val conflicts = (0 until n).map { i =>
    val base = addresses(i) & ~63.U(64.W)
    val overlap = incomingBase === base ||
      (crosses(i) && incomingBase === base + 64.U) ||
      (incomingCrosses && incomingBase + 64.U === base) ||
      (incomingCrosses && crosses(i) && incomingBase + 64.U === base + 64.U)
    states(i) =/= idle && (incoming.write || writes(i)) && overlap
  }.reduce(_ || _)
  val canAccept = !io.flush && states(incoming.tag) === idle && !conflicts
  val skipWrite = incoming.write && !incoming.mask.orR
  when(io.client.req.fire) {
    assert(incoming.bytes > 0.U && incoming.bytes <= 64.U, "Invalid EVU logical memory size")
    when(incoming.fullLineData) {
      assert(incoming.write && incoming.addr(5, 0) === 0.U && incoming.bytes === 64.U,
        "Premerged EVU data must cover one aligned cache line")
    }
    addresses(incoming.tag) := incoming.addr
    writes(incoming.tag) := incoming.write
    dropped(incoming.tag) := false.B
    errors(incoming.tag) := false.B
    faults(incoming.tag) := EvuFault.None
  }

  // Never flush this queue: WidthWidget may already have sent the first A
  // beat while its 64-byte input is stalled. Such requests must drain.
  val outgoing = Module(new Queue(new EvuLineMemoryRequest(p), 1))
  io.memory.req <> outgoing.io.deq

  val d = io.memory.resp.bits
  val dState = states(d.tag)
  val dWrite = writes(d.tag)
  val dSecond = second(d.tag)
  val dCrosses = crosses(d.tag)
  val readData = Wire(UInt(512.W))
  val finish = WireDefault(true.B)
  val complete = io.memory.resp.fire && !dropped(d.tag) && !io.flush

  if (alignedOnly) {
    // The coalescer has already aligned each Get and fully assembled each Put.
    // Copy the payload to the outgoing queue at acceptance and keep only
    // response ownership per tag.
    outgoing.io.enq.valid := io.client.req.valid && canAccept && !skipWrite
    outgoing.io.enq.bits := incoming
    outgoing.io.enq.bits.data := Mux(incoming.write, incoming.data, 0.U)
    outgoing.io.enq.bits.mask := Mux(incoming.write, incoming.mask, Fill(64, 1.U(1.W)))
    outgoing.io.enq.bits.fullLineData := incoming.write
    io.client.req.ready := canAccept && (skipWrite || outgoing.io.enq.ready)
    when(io.client.req.fire) {
      assert(incoming.addr(5, 0) === 0.U && incoming.bytes === 64.U &&
        (!incoming.write || skipWrite || incoming.fullLineData || incoming.mask.andR),
        "Aligned adapter requires full physical requests")
      states(incoming.tag) := Mux(skipWrite, respond, Mux(incoming.write, writeWait, readWait))
    }
    readData := Mux(d.error, 0.U, d.data)
  } else {
    val jobIds = Reg(Vec(n, chiselTypeOf(incoming.jobId)))
    val epochs = Reg(Vec(n, chiselTypeOf(incoming.epoch)))
    val firstMasks = Reg(Vec(n, UInt(64.W)))
    val secondMasks = Reg(Vec(n, UInt(64.W)))
    val crossingStoreData = Reg(Vec(n, UInt(512.W)))
    val incomingMasks = (Cat(0.U(64.W), incoming.mask) << incoming.addr(5, 0))(127, 0)
    val firstMask = incomingMasks(63, 0)
    io.client.req.ready := canAccept
    when(io.client.req.fire) {
      second(incoming.tag) := false.B
      crosses(incoming.tag) := incomingCrosses
      jobIds(incoming.tag) := incoming.jobId
      epochs(incoming.tag) := incoming.epoch
      firstMasks(incoming.tag) := firstMask
      secondMasks(incoming.tag) := incomingMasks(127, 64)
      when(incoming.write && incomingCrosses) { crossingStoreData(incoming.tag) := incoming.data }
      lineData(incoming.tag) := Mux(incoming.write,
        (incoming.data << (incoming.addr(5, 0) << 3))(511, 0), 0.U)
      states(incoming.tag) := Mux(skipWrite, respond,
        Mux(incoming.write && (firstMask.andR || incoming.fullLineData), writeReq, readReq))
    }

    val arbiter = Module(new RRArbiter(UInt(p.memoryTagWidth.W), n))
    for (i <- 0 until n) {
      arbiter.io.in(i).valid := !io.flush && (states(i) === readReq || states(i) === writeReq)
      arbiter.io.in(i).bits := i.U
      when(arbiter.io.in(i).fire) {
        states(i) := Mux(states(i) === readReq, readWait, writeWait)
      }
    }
    val tag = arbiter.io.out.bits
    val put = states(tag) === writeReq
    arbiter.io.out.ready := outgoing.io.enq.ready
    outgoing.io.enq.valid := arbiter.io.out.valid
    outgoing.io.enq.bits.addr := (addresses(tag) & ~63.U(64.W)) + Mux(second(tag), 64.U, 0.U)
    outgoing.io.enq.bits.data := lineData(tag)
    // The physical Put is full. The mask attributes bytes for difftest.
    outgoing.io.enq.bits.mask := Mux(put, Mux(second(tag), secondMasks(tag), firstMasks(tag)), Fill(64, 1.U(1.W)))
    outgoing.io.enq.bits.fullLineData := put
    outgoing.io.enq.bits.bytes := 64.U
    outgoing.io.enq.bits.write := put
    outgoing.io.enq.bits.tag := tag
    outgoing.io.enq.bits.jobId := jobIds(tag)
    outgoing.io.enq.bits.epoch := epochs(tag)

    val offset = addresses(d.tag)(5, 0) << 3
    val savedData = lineData(d.tag)
    val secondMask = secondMasks(d.tag)
    val partMask = Mux(dSecond, secondMask, firstMasks(d.tag))
    val byteMask = FillInterleaved(8, partMask)
    val combined = Cat(Mux(dSecond && !d.error, d.data, 0.U(512.W)),
      Mux(dSecond, savedData, Mux(d.error, 0.U, d.data)))
    readData := (combined >> offset)(511, 0)
    val rmw = dState === readWait && dWrite
    val nextPart = !dSecond && dCrosses
    when(complete && !d.error) {
      when(rmw) {
        lineData(d.tag) := (d.data & ~byteMask) | (savedData & byteMask)
        states(d.tag) := writeReq
        finish := false.B
      }.elsewhen(nextPart) {
        second(d.tag) := true.B
        when(dWrite) {
          val remaining = Cat(0.U(512.W), crossingStoreData(d.tag)) << offset
          lineData(d.tag) := remaining(1023, 512)
        }.otherwise {
          lineData(d.tag) := d.data
        }
        val noSecondWrite = dWrite && !secondMask.orR
        states(d.tag) := Mux(dWrite && secondMask.andR, writeReq, readReq)
        finish := noSecondWrite
      }
    }
  }
  io.partialWrite := io.client.req.fire && incoming.write && incoming.mask.orR &&
    (!incoming.mask.andR || incoming.bytes =/= 64.U || incoming.addr(5, 0) =/= 0.U)

  val responses = Module(new RRArbiter(UInt(p.memoryTagWidth.W), n))
  for (i <- 0 until n) {
    responses.io.in(i).valid := states(i) === respond && !io.flush
    responses.io.in(i).bits := i.U
    when(responses.io.in(i).fire) { states(i) := idle }
  }

  val waiting = dState === readWait || dState === writeWait
  io.memory.resp.ready := waiting
  // Buffered responses have priority. A single-line final response can pass
  // through, but an RMW Get must still issue its Put and wait for that Ack.
  // D is accepted independently of client readiness; results/states retain
  // the response if the bypass loses arbitration or the client backpressures.
  val finalResponse = complete && !dCrosses && (d.error || dState === writeWait || !dWrite)
  val bypass = finalResponse && !responses.io.out.valid
  val bufferedTag = responses.io.out.bits
  io.client.resp.valid := responses.io.out.valid || bypass
  io.client.resp.bits.tag := Mux(bypass, d.tag, bufferedTag)
  io.client.resp.bits.data := Mux(bypass, Mux(dWrite, 0.U, readData),
    Mux(writes(bufferedTag), 0.U, lineData(bufferedTag)))
  io.client.resp.bits.error := Mux(bypass, d.error, errors(bufferedTag))
  io.client.resp.bits.fault := Mux(bypass, Mux(d.error, d.fault, EvuFault.None), faults(bufferedTag))
  responses.io.out.ready := io.client.resp.ready
  val bypassFire = bypass && io.client.resp.fire
  when(io.memory.resp.valid) {
    assert(waiting, "EVU received an HBL2 response for a free or non-waiting tag")
  }

  when(io.memory.resp.fire) {
    when(dropped(d.tag) || io.flush) {
      states(d.tag) := idle
      dropped(d.tag) := false.B
    }.elsewhen(finish) {
      states(d.tag) := Mux(bypassFire, idle, respond)
      when(!bypassFire) {
        when(!dWrite) { lineData(d.tag) := readData }
        errors(d.tag) := d.error
        faults(d.tag) := Mux(d.error, d.fault, EvuFault.None)
      }
    }
  }
  for (i <- 0 until n) {
    when(io.flush) {
      when(states(i) === readWait || states(i) === writeWait) {
        when(!(io.memory.resp.fire && d.tag === i.U)) { dropped(i) := true.B }
      }.otherwise {
        states(i) := idle
        dropped(i) := false.B
      }
    }
  }
  io.busy := states.map(_ =/= idle).reduce(_ || _) || outgoing.io.deq.valid
}
