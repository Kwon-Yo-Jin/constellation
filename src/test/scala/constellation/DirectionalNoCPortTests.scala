package constellation

import chisel3._
import chisel3.util._
import chiseltest._
import constellation.channel._
import constellation.noc.{NoC, NoCParams}
import constellation.router.{Router, UserRouterParams}
import constellation.routing._
import constellation.topology._
import freechips.rocketchip.diplomacy.LazyModule
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec

private class DirectionalNoCTransferTester(params: NoCParams)(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(16.W)))
    val out = Decoupled(UInt(16.W))
  })
  val noc = Module(LazyModule(new NoC(params)).module)
  noc.io.router_clocks.foreach { c =>
    c.clock := clock
    c.reset := reset
  }
  val ingress = noc.io.ingress.head.flit
  ingress.valid := io.in.valid
  ingress.bits.head := true.B
  ingress.bits.tail := true.B
  ingress.bits.payload := io.in.bits
  ingress.bits.egress_id := 0.U
  io.in.ready := ingress.ready

  val egress = noc.io.egress.head.flit
  io.out.valid := egress.valid
  io.out.bits := egress.bits.payload
  egress.ready := io.out.ready
  when (egress.valid) {
    assert(egress.bits.head && egress.bits.tail)
    assert(egress.bits.ingress_id === 0.U)
  }
}

class DirectionalNoCPortTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "NoC directional port wiring"

  private implicit val p: Parameters = Parameters.empty

  private def params(
    topology: PhysicalTopology,
    routing: PhysicalTopology => RoutingRelation,
    flows: Seq[FlowParams]): NoCParams = NoCParams(
    topology = topology,
    channelParamGen = (_, _) => UserChannelParams(Seq(UserVirtualChannelParams(2))),
    ingresses = (0 until topology.nNodes).map(UserIngressParams(_)),
    egresses = (0 until topology.nNodes).map(UserEgressParams(_)),
    flows = flows,
    routingRelation = routing)

  private def allToAll(topology: PhysicalTopology): Seq[FlowParams] =
    Seq.tabulate(topology.nNodes, topology.nNodes) { (src, dst) =>
      FlowParams(src, dst, 0, fifo = true)
    }.flatten

  private def build(params: NoCParams): NoC = LazyModule(new NoC(params))

  private def router(noc: NoC, node: Int): Router = noc.routers.find(_.nodeId == node).get

  private def inputNeighbors(r: Router): Map[Int, Int] =
    r.realInputSlots.zip(r.inParams.map(_.srcId)).toMap

  private def outputNeighbors(r: Router): Map[Int, Int] =
    r.realOutputSlots.zip(r.outParams.map(_.destId)).toMap

  private def checkNodeViews(noc: NoC): Unit = noc.routers.foreach { r =>
    assert(r.realInputSlots.distinct.size == r.realInputSlots.size)
    assert(r.realOutputSlots.distinct.size == r.realOutputSlots.size)
    assert(r.realDestNodes == r.realInputSlots.map(r.destNodes(_)))
    assert(r.realSourceNodes == r.realOutputSlots.map(r.sourceNodes(_)))
  }

  it should "keep compass slots unchanged at corners and interior routers" in {
    val topology = RucheMesh2D(3, 3, 2, 2)
    val noc = build(params(topology, RucheMesh2DDimensionOrderedRouting(), allToAll(topology)))
    checkNodeViews(noc)
    assert(noc.routers.size == 9)
    noc.routers.foreach { r =>
      assert(r.destNodes.size == 8)
      assert(r.sourceNodes.size == 8)
    }

    // W/E/S/N occupy 0/1/2/3; Ruche W/E/S/N occupy 4/5/6/7.
    // Input direction describes the source neighbor, not the direction of travel.
    for ((node, expected) <- Seq(
      0 -> Map(1 -> 1, 3 -> 3, 5 -> 2, 7 -> 6),
      4 -> Map(0 -> 3, 1 -> 5, 2 -> 1, 3 -> 7),
      8 -> Map(0 -> 7, 2 -> 5, 4 -> 6, 6 -> 2))) {
      assert(inputNeighbors(router(noc, node)) == expected)
      assert(outputNeighbors(router(noc, node)) == expected)
    }
    assert(inputNeighbors(router(noc, 1))(0) == 0)
    assert(outputNeighbors(router(noc, 0))(1) == 1)
  }

  it should "leave holes when flow pruning removes physically present directions" in {
    val topology = RucheMesh2D(3, 3, 2, 2)
    val localFlows = (0 until topology.nNodes).map(i => FlowParams(i, i, 0))
    val flows = localFlows ++ Seq(FlowParams(0, 3, 0), FlowParams(0, 6, 0), FlowParams(6, 0, 0))
    val noc = build(params(topology, RucheMesh2DDimensionOrderedRouting(), flows))
    checkNodeViews(noc)
    val southWest = router(noc, 0)
    assert(topology.channelMultiplicity(0, 1) == 1)
    assert(topology.channelMultiplicity(0, 2) == 1)
    assert(!noc.allChannelParams.exists(c => c.srcId == 0 && (c.destId == 1 || c.destId == 2)))
    assert(southWest.destNodes.size == 8)
    assert(southWest.sourceNodes.size == 8)
    assert(inputNeighbors(southWest) == Map(7 -> 6))
    assert(outputNeighbors(southWest) == Map(3 -> 3, 7 -> 6))
    assert(inputNeighbors(router(noc, 3)) == Map(2 -> 0))
    assert(inputNeighbors(router(noc, 6)) == Map(6 -> 0))
    assert(outputNeighbors(router(noc, 6)) == Map(6 -> 0))
  }

  it should "retain separate regular and factor-one Ruche channels to the same neighbor" in {
    val topology = RucheMesh2D(2, 2, 1, 1)
    val noc = build(params(topology, RucheMesh2DDimensionOrderedRouting(), allToAll(topology)))
    checkNodeViews(noc)
    val corner = router(noc, 0)
    assert(noc.allChannelParams.count(c => c.srcId == 0 && c.destId == 1) == 2)
    assert(outputNeighbors(corner) == Map(1 -> 1, 3 -> 2, 5 -> 1, 7 -> 2))
    assert(inputNeighbors(corner) == Map(1 -> 1, 3 -> 2, 5 -> 1, 7 -> 2))
    val eastNeighbor = router(noc, 1)
    assert(inputNeighbors(eastNeighbor)(0) == 0)
    assert(inputNeighbors(eastNeighbor)(4) == 0)
    assert(corner.sourceNodes(1) ne corner.sourceNodes(5))
    assert(eastNeighbor.destNodes(0) ne eastNeighbor.destNodes(4))
  }

  it should "preserve the generic port layout for a non-grid topology" in {
    val topology = UnidirectionalLine(3)
    val flows = (0 until 3).map(i => FlowParams(i, i, 0)) :+ FlowParams(0, 2, 0)
    val noc = build(params(topology, UnidirectionalLineRouting(), flows))
    checkNodeViews(noc)
    assert(noc.routers.size == 3)
    assert(inputNeighbors(router(noc, 0)).isEmpty)
    assert(outputNeighbors(router(noc, 0)) == Map(0 -> 1))
    assert(inputNeighbors(router(noc, 1)) == Map(0 -> 0))
    assert(outputNeighbors(router(noc, 1)) == Map(0 -> 2))
    assert(inputNeighbors(router(noc, 2)) == Map(0 -> 1))
    assert(outputNeighbors(router(noc, 2)).isEmpty)
  }

  it should "deliver through sparse Ruche and local slots with output backpressure" in {
    // The only route is 0 --Ruche E(slot 5)--> 2 --N(slot 3)--> 5.
    // Its incoming slots are Ruche W(4) and S(2), with holes on both routers.
    val nocParams = NoCParams(
      topology = RucheMesh2D(3, 2, 2, 0),
      channelParamGen = (_, _) => UserChannelParams(Seq(UserVirtualChannelParams(2))),
      routerParams = _ => UserRouterParams(payloadBits = 16),
      ingresses = Seq(UserIngressParams(0, payloadBits = 16)),
      egresses = Seq(UserEgressParams(5, payloadBits = 16)),
      flows = Seq(FlowParams(0, 0, 0, fifo = true)),
      routingRelation = RucheMesh2DDimensionOrderedRouting())
    test(new DirectionalNoCTransferTester(nocParams))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.in.bits.poke(0.U)
        dut.io.out.ready.poke(false.B)
        dut.clock.step(2)

        dut.io.in.bits.poke("h35a7".U)
        dut.io.in.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 100) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100, "NoC did not accept the packet")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100, "Packet did not reach the egress through the fixed slots")
        for (_ <- 0 until 3) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.expect("h35a7".U)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        for (_ <- 0 until 5) {
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
        }
      }
  }
}
