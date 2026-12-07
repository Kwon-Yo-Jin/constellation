package constellation

import chisel3._
import chiseltest._
import constellation.routing._
import constellation.topology._
import org.scalatest.flatspec.AnyFlatSpec

private class DirectionalHardwareRoutingTester(
  topo: Mesh2DLikePhysicalTopology,
  policies: Seq[RoutingRelation],
  nVC: Int) extends Module {
  private val ids = NodeIdLayout(topo)
  private val ports = DirectionalPortLayout(topo).get.ports
  val io = IO(new Bundle {
    val source = Input(UInt(ids.width.W))
    val node = Input(UInt(ids.width.W))
    val next = Input(Vec(ports.size, UInt(ids.width.W)))
    val dest = Input(UInt(ids.width.W))
    val ingress = Input(Bool())
    val sourceVC = Input(UInt(3.W))
    val nextVC = Input(UInt(3.W))
    val vnet = Input(UInt(1.W))
    val directional = Output(Vec(policies.size, Vec(ports.size, Bool())))
    val generic = Output(Vec(policies.size, Vec(ports.size, Bool())))
  })
  private val source = HardwareRoutingChannel(io.source, io.node, io.sourceVC, nVC, io.ingress)
  private val flow = HardwareRoutingFlow(io.vnet, io.source, io.dest)
  for ((policy, policyIndex) <- policies.zipWithIndex; (port, slot) <- ports.zipWithIndex) {
    val hardware = policy.hardwareRouting.get
    val next = HardwareRoutingChannel(io.node, io.next(slot), io.nextVC, nVC, false.B)
    io.generic(policyIndex)(slot) := hardware(source, next, flow)
    // Constants deliberately replace both neighbor IDs. A directional policy
    // must depend only on the current coordinate, destination, VC and slot.
    io.directional(policyIndex)(slot) := hardware(
      source.copyWith(src = 0.U), next.copyWith(dst = 0.U, port = Some(port)), flow)
  }
}

class DirectionalHardwareRoutingTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Fixed-direction mesh and Ruche hardware routing"

  private val topologies: Seq[Mesh2DLikePhysicalTopology] = Seq(
    Mesh2D(3, 2),
    Mesh2D(1, 1),
    RucheMesh2D(5, 4, 3, 2),
    RucheMesh2D(4, 3, 1, 1),
    RucheMesh2D(3, 4, 0, 2),
    RucheMesh2D(4, 1, 2, 0),
    RucheMesh2D(1, 4, 0, 2),
    RucheMesh2D(1, 1, 0, 0))
  private val nVC = 5

  for (topo <- topologies) {
    it should s"match reference routing, including VC wrappers, for $topo" in {
      val dimensionOrdered: Int => (PhysicalTopology => RoutingRelation) = topo match {
        case _: RucheMesh2D => first => RucheMesh2DDimensionOrderedRouting(first)
        case _ => first => Mesh2DDimensionOrderedRouting(first)
      }
      val minimal: PhysicalTopology => RoutingRelation = topo match {
        case _: RucheMesh2D => RucheMesh2DMinimalRouting()
        case _ => Mesh2DMinimalRouting()
      }
      val escape = EscapeChannelRouting(dimensionOrdered(0), minimal)
      val policies = Seq(
        dimensionOrdered(0)(topo),
        dimensionOrdered(1)(topo),
        minimal(topo),
        escape(topo),
        EscapeChannelRouting(dimensionOrdered(1), minimal, nEscapeChannels = 2)(topo),
        NonblockingVirtualSubnetworksRouting(dimensionOrdered(0), 2, 2)(topo),
        NonblockingVirtualSubnetworksRouting(escape, 2, 1)(topo),
        BlockingVirtualSubnetworksRouting(escape, 2, 1)(topo))
      assert(policies.forall(_.hardwareRouting.exists(_.supportsDirectionalPorts)))
      val ids = NodeIdLayout(topo)
      val slots = DirectionalPortLayout(topo).get

      test(new DirectionalHardwareRoutingTester(topo, policies, nVC))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          def check(node: Int, dest: Int, ingress: Boolean = true,
            sourceVC: Int = 0, nextVC: Int = 4, vnet: Int = 0): Unit = {
            val neighbors = slots.ports.indices.map(slots.neighbor(node, _))
            val previous = neighbors.flatten.headOption.getOrElse(node)
            dut.io.source.poke(ids.encode(previous).U)
            dut.io.node.poke(ids.encode(node).U)
            dut.io.dest.poke(ids.encode(dest).U)
            dut.io.ingress.poke(ingress.B)
            dut.io.sourceVC.poke(sourceVC.U)
            dut.io.nextVC.poke(nextVC.U)
            dut.io.vnet.poke(vnet.U)
            neighbors.zipWithIndex.foreach { case (neighbor, slot) =>
              dut.io.next(slot).poke(ids.encode(neighbor.getOrElse(node)).U)
            }
            val source = ChannelRoutingInfo(
              if (ingress) -1 else previous, node, sourceVC, if (ingress) 1 else nVC)
            val flow = FlowRoutingInfo(previous, dest, vnet, previous, 0, dest, 0, fifo = false)
            for ((policy, policyIndex) <- policies.zipWithIndex; (neighbor, slot) <- neighbors.zipWithIndex) {
              val expected = neighbor.exists { next =>
                policy.rel(source, ChannelRoutingInfo(node, next, nextVC, nVC), flow)
              }
              val clue = s"policy $policyIndex, node $node, slot $slot, dest $dest, " +
                s"ingress $ingress, VC $sourceVC -> $nextVC, vnet $vnet"
              dut.io.directional(policyIndex)(slot).expect(expected.B, clue)
              if (neighbor.nonEmpty) dut.io.generic(policyIndex)(slot).expect(expected.B, clue)
            }
          }

          // Exhaust every legal coordinate/destination pair, including local
          // delivery, disabled axes, boundary holes, and Ruche remainders.
          for (node <- 0 until topo.nNodes; dest <- 0 until topo.nNodes) check(node, dest)

          // Test ingress and transit across every escape/dedicated/shared VC
          // class, on both virtual networks, from corners and an interior node.
          for {
            node <- Seq(0, topo.nNodes / 2, topo.nNodes - 1).distinct
            dest <- Seq(0, topo.nNodes - 1).distinct
            ingress <- Seq(true, false)
            sourceVC <- 0 until (if (ingress) 1 else nVC)
            nextVC <- 0 until nVC
            vnet <- 0 until 2
          } check(node, dest, ingress, sourceVC, nextVC, vnet)
        }
    }
  }
}
