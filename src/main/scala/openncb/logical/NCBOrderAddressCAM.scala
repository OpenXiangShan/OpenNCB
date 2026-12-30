package cc.xiangshan.openncb.logical

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.cde.config.Field
import cc.xiangshan.openncb.WithNCBParameters
import cc.xiangshan.openncb.chi.WithCHIParameters
import cc.xiangshan.openncb.debug.DebugBundle
import cc.xiangshan.openncb.debug.DebugSignal
import cc.xiangshan.openncb.debug.DebugElement
import cc.xiangshan.openncb.util.ParallelMux
import cc.xiangshan.openncb.util.XZBarrier
import cc.xiangshan.openncb.util.ValidMux


/*
* NCB Address CAM for transaction address-order maintainence. 
*/
object NCBOrderAddressCAM {

    case class PublicParameters (
    )

    case object PublicParametersKey extends Field[PublicParameters]
}

class NCBOrderAddressCAM(implicit val p: Parameters)
        extends Module with WithCHIParameters
                       with WithNCBParameters {

    // public parameters
    val param   = p.lift(NCBOrderAddressCAM.PublicParametersKey)
        .getOrElse(new NCBOrderAddressCAM.PublicParameters)

    // local parameters
    val paramLineOffsetWidth  = 6
    val paramLineAddrWidth    = paramCHI.reqAddrWidth - paramLineOffsetWidth
    def paramGranuleCount     = 64 / paramNCB.axiMasterOrderGranularity
    def paramCAMCapacity      = paramNCB.outstandingDepth


    /*
    * Port I/O: Allocate 
    * 
    * @io input     en       : Allocation Enable.
    * @io input     strb     : Allocation Strobe, one-hot addressing.
    * @io input     lineAddr : 64-byte cache-line address.
    * @io input     granules : Ordering granules covered by the transaction.
    */
    class AllocatePort extends Bundle {
        val en          = Input(Bool())
        val strb        = Input(Vec(paramCAMCapacity, Bool()))
        val lineAddr    = Input(UInt(paramLineAddrWidth.W))
        val granules    = Input(UInt(paramGranuleCount.W))
    }

    /*
    * Port I/O: Free
    * 
    * @io input     strb    : Free Strobe, one-hot addressing.
    */
    class FreePort extends Bundle {
        val strb        = Input(Vec(paramCAMCapacity, Bool()))
    }

    /*
    * Port I/O: Query 
    * 
    * @io input     lineAddr    : 64-byte cache-line address.
    * @io input     granules    : Ordering granules covered by the transaction.
    * @io output    resultValid : Query Result Valid.
    * @io output    resultIndex : Query Result Index for single-head ordering.
    * @io output    resultMask  : All matching transaction indices.
    */
    class QueryPort extends Bundle {
        val lineAddr    = Input(UInt(paramLineAddrWidth.W))
        val granules    = Input(UInt(paramGranuleCount.W))
        val resultValid = Output(Bool())
        val resultIndex = Output(UInt(paramNCB.outstandingIndexWidth.W))
        val resultMask  = Output(UInt(paramCAMCapacity.W))
    }


    /*
    * Module I/O 
    */
    val io = IO(new Bundle {
        // allocate port
        val allocate        = new AllocatePort

        // free port
        val free            = new FreePort

        // query port
        val query           = new QueryPort
    })

    
    // CAM Registers
    class CAMEntry extends Bundle {
        val valid       = Bool()
        val lineAddr    = UInt(paramLineAddrWidth.W)
        val granules    = UInt(paramGranuleCount.W)
    }

    protected val regCAM  = RegInit(init = VecInit(Seq.fill(paramCAMCapacity){
        val resetValue  = Wire(new CAMEntry)
        resetValue.valid    := false.B
        resetValue.lineAddr := DontCare
        resetValue.granules := DontCare
        resetValue
    }))


    // CAM comparators
    def funcCompare(aAddr: UInt, aGranules: UInt, bAddr: UInt, bGranules: UInt) = {
        (aAddr === bAddr) && (aGranules & bGranules).orR
    }

    def funcCovered(aAddr: UInt, aGranules: UInt, bAddr: UInt, bGranules: UInt) = {
        (aAddr === bAddr) && ((aGranules & ~bGranules) === 0.U)
    }


    // CAM update logic
    regCAM.zipWithIndex.foreach({ case (entry, i) => {

        // Replace an older entry only when the new transaction covers its complete
        // footprint. Otherwise, retain it so later queries cannot lose its ordering.
        when (io.allocate.en) {
            when (io.allocate.strb(i)) {
                entry.valid    := true.B
                entry.lineAddr := io.allocate.lineAddr
                entry.granules := io.allocate.granules

            }.elsewhen (entry.valid && funcCovered(
                entry.lineAddr, entry.granules,
                io.allocate.lineAddr, io.allocate.granules)) {
                entry.valid := false.B
            }
        }

        // CAM entry free
        when (io.free.strb(i)) {
            entry.valid := false.B
        }
    }})


    // CAM query logic
    val logicCAMHit = regCAM.map(entry => {
        ValidMux(entry.valid, funcCompare(
            entry.lineAddr, entry.granules,
            io.query.lineAddr, io.query.granules))
    })

    io.query.resultValid := VecInit(logicCAMHit).asUInt.orR
    io.query.resultMask  := VecInit(logicCAMHit).asUInt
    if (paramNCB.useAddressOrderVector) {
        io.query.resultIndex := 0.U
    } else {
        io.query.resultIndex := ParallelMux(logicCAMHit.zipWithIndex.map({ case(entry, i) => {
            (entry, i.U(paramNCB.outstandingIndexWidth.W))
        }}))
    }


    // assertions & debugs
    /*
    * Port I/O: Debug 
    */
    class DebugPort extends DebugBundle {
        val AllocateNotOneHot           = Output(Bool())
        val QueryResultMultipleHit      = Output(Bool())
        val DoubleAllocation            = Output(Vec(paramCAMCapacity, Bool()))
    }

    @DebugSignal
    val debug   = IO(new DebugPort)

    @DebugElement
    protected val debugRegCAMFreeable   = RegInit(
        init = VecInit(Seq.fill(paramCAMCapacity)(false.B)))

    debugRegCAMFreeable.zipWithIndex.foreach({ case (entry, i) => {

        when (io.free.strb(i)) {
            entry   := false.B
        }

        when (io.allocate.en & io.allocate.strb(i)) {
            entry   := true.B
        }
    }})

    /*
    * @assertion AllocateNotOneHot 
    *   The allocation strobe must be one-hot. Only one exactly entry was allowed to be
    *   allocated at a time.
    */
    debug.AllocateNotOneHot := io.allocate.en && PopCount(io.allocate.strb) =/= 1.U
    assert(!debug.AllocateNotOneHot,
        "multiple or zero allocation")

    /*
    * @assertion QueryResultMultipleHit
    *   Single-head ordering must have at most one matching entry. Multiple hits are
    *   expected and consumed as a dependency vector by sub-line ordering.
    */
    if (paramNCB.useAddressOrderVector) {
        debug.QueryResultMultipleHit := false.B
    } else {
        val debugWireQueryHit = regCAM.map(entry => {
            XZBarrier(entry.valid, funcCompare(
                entry.lineAddr, entry.granules,
                io.query.lineAddr, io.query.granules))
        })
        debug.QueryResultMultipleHit := PopCount(debugWireQueryHit) > 1.U
        assert(!debug.QueryResultMultipleHit,
            "multiple query result hit")
    }

    /*
    * @assertion DoubleAllocation
    *   A yet allocated entry was not allowed to be allocated again.
    */
    (0 until paramCAMCapacity).foreach(i => {
        debug.DoubleAllocation(i) := io.allocate.en && io.allocate.strb(i) && (regCAM(i).valid || debugRegCAMFreeable(i))
        assert(!debug.DoubleAllocation(i),
            s"double allocation at [${i}]")
    })
}
