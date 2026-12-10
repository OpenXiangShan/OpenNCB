package cc.xiangshan.openncb

import chisel3._
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.cde.config.Field
import cc.xiangshan.openncb.axi.WithAXI4Parameters
import cc.xiangshan.openncb.axi.intf.AXI4InterfaceMaster
import cc.xiangshan.openncb.chi.WithCHIParameters
import cc.xiangshan.openncb.chi.intf.CHISNFInterface
import cc.xiangshan.openncb.logical._
import cc.xiangshan.openncb.logical.chi._
import cc.xiangshan.openncb.debug.DebugSignal


/*
* NCB-200: Non-coherent CHI Bridge (CHI SN-F to AXI-4 Master)
*/
class NCB200(implicit val p: Parameters) 
        extends Module with WithAXI4Parameters
                       with WithCHIParameters
                       with WithNCBParameters
{
    val io = IO(new Bundle {
        // CHI SN-F port
        val chi                 = CHISNFInterface()

        // AXI master port
        val axi                 = AXI4InterfaceMaster()
    })

    require(paramNCB.outstandingIndexWidth <= paramCHI.rspDBIDWidth,
        s"The 'outstandingIndexWidth' exceeds the CHI DBID width: " +
        s"outstandingIndexWidth = ${paramNCB.outstandingIndexWidth}, " +
        s"chi.rspDBIDWidth = ${paramCHI.rspDBIDWidth}")

    require(paramNCB.axiConstantARID ||
            paramAXI4.idWidth >= paramNCB.outstandingIndexWidth,
        s"The 'axi.idWidth' must be at least 'outstandingIndexWidth' when " +
        s"'axiConstantARID' is false: axi.idWidth = ${paramAXI4.idWidth}, " +
        s"outstandingIndexWidth = ${paramNCB.outstandingIndexWidth}")

    require(paramNCB.axiConstantAWID ||
            paramAXI4.idWidth >= paramNCB.outstandingIndexWidth,
        s"The 'axi.idWidth' must be at least 'outstandingIndexWidth' when " +
        s"'axiConstantAWID' is false: axi.idWidth = ${paramAXI4.idWidth}, " +
        s"outstandingIndexWidth = ${paramNCB.outstandingIndexWidth}")

    val axiIdValueLimit = BigInt(1) << paramAXI4.idWidth

    require(!paramNCB.axiConstantARID ||
            (paramNCB.axiConstantARIDValue >= 0 &&
             BigInt(paramNCB.axiConstantARIDValue) < axiIdValueLimit),
        s"The 'axiConstantARIDValue' must be in the range [0, ${axiIdValueLimit - 1}] " +
        s"when 'axiConstantARID' is true: axiConstantARIDValue = " +
        s"${paramNCB.axiConstantARIDValue}, axi.idWidth = ${paramAXI4.idWidth}")

    require(!paramNCB.axiConstantAWID ||
            (paramNCB.axiConstantAWIDValue >= 0 &&
             BigInt(paramNCB.axiConstantAWIDValue) < axiIdValueLimit),
        s"The 'axiConstantAWIDValue' must be in the range [0, ${axiIdValueLimit - 1}] " +
        s"when 'axiConstantAWID' is true: axiConstantAWIDValue = " +
        s"${paramNCB.axiConstantAWIDValue}, axi.idWidth = ${paramAXI4.idWidth}")

    require(!paramNCB.axiConstantAWQoS ||
            (paramNCB.axiConstantAWQoSValue >= 0 &&
             paramNCB.axiConstantAWQoSValue <= 15),
        s"The 'axiConstantAWQoSValue' must be in the range [0, 15] " +
        s"when 'axiConstantAWQoS' is true: axiConstantAWQoSValue = " +
        s"${paramNCB.axiConstantAWQoSValue}")

    require(paramNCB.axiAWRegionValue >= 0 && paramNCB.axiAWRegionValue <= 15,
        s"The 'axiAWRegionValue' must be in the range [0, 15]: " +
        s"axiAWRegionValue = ${paramNCB.axiAWRegionValue}")

    require(!paramNCB.axiConstantARQoS ||
            (paramNCB.axiConstantARQoSValue >= 0 &&
             paramNCB.axiConstantARQoSValue <= 15),
        s"The 'axiConstantARQoSValue' must be in the range [0, 15] " +
        s"when 'axiConstantARQoS' is true: axiConstantARQoSValue = " +
        s"${paramNCB.axiConstantARQoSValue}")

    require(paramNCB.axiARRegionValue >= 0 && paramNCB.axiARRegionValue <= 15,
        s"The 'axiARRegionValue' must be in the range [0, 15]: " +
        s"axiARRegionValue = ${paramNCB.axiARRegionValue}")


    // Module: LinkActive RX Manager
    val uLinkActiveRX   = Module(new CHILinkActiveManagerRX)

    uLinkActiveRX.io.goRunReady     := true.B

    uLinkActiveRX.io.linkactiveReq  := io.chi.rxlinkactivereq
    io.chi.rxlinkactiveack          := uLinkActiveRX.io.linkactiveAck

    // Module: LinkActive TX Manager
    val uLinkActiveTX   = Module(new CHILinkActiveManagerTX)

    uLinkActiveTX.io.goActivateReady    := true.B
    uLinkActiveTX.io.goDeactivateReady  := false.B

    io.chi.txlinkactivereq          := uLinkActiveTX.io.linkactiveReq
    uLinkActiveTX.io.linkactiveAck  := io.chi.txlinkactiveack

    // Module: Address Order Maintainence CAM
    val uOrderAddressCAM        = Module(new NCBOrderAddressCAM)

    // Module: Request Order Maintainence CAM
    val uOrderRequestCAM        = Module(new NCBOrderRequestCAM)

    // Module: Transaction Free List
    val uTransactionFreeList    = Module(new NCBTransactionFreeList)

    // Module: Transaction Age Matrix
    val uTransactionAgeMatrix   = Module(new NCBTransactionAgeMatrix)

    // Module: Transaction Queue
    val uTransactionQueue       = Module(new NCBTransactionQueue)

    // Module: Transaction Data Payload
    val uTransactionPayload     = Module(new NCBTransactionPayload)

    /*
    * Upstream CHI Channel Subordinates
    */
    val uRXREQ  = NCBUpstreamRXREQ(uLinkActiveRX,
                                   uTransactionFreeList,
                                   uTransactionAgeMatrix,
                                   uOrderAddressCAM,
                                   uOrderRequestCAM,
                                   uTransactionQueue,
                                   uTransactionPayload)

    val uRXDAT  = NCBUpstreamRXDAT(uLinkActiveRX,
                                   uTransactionQueue,
                                   uTransactionPayload)

    // RXLINKACTIVEACK must remain asserted until both channels stop granting credits and drain them.
    uLinkActiveRX.io.goStopReady  := uRXREQ.io.linkCreditEmpty && uRXDAT.io.linkCreditEmpty

    val uTXRSP  = NCBUpstreamTXRSP(uLinkActiveTX,
                                   uTransactionAgeMatrix,
                                   uTransactionQueue)

    val uTXDAT  = NCBUpstreamTXDAT(uLinkActiveTX,
                                   uTransactionAgeMatrix,
                                   uTransactionQueue,
                                   uTransactionPayload)

    // Queue ownership ends before the two-stage response pipelines drain.
    // Keep protocol activity asserted through the last externally visible flit.
    io.chi.txsactive    := !uTransactionFreeList.io.empty ||
                           uTXRSP.io.txrsp.flitpend ||
                           uTXRSP.io.txrsp.flitv    ||
                           uTXDAT.io.txdat.flitpend ||
                           uTXDAT.io.txdat.flitv

    io.chi.rxreq <> uRXREQ.io.rxreq
    io.chi.rxdat <> uRXDAT.io.rxdat
    io.chi.txrsp <> uTXRSP.io.txrsp
    io.chi.txdat <> uTXDAT.io.txdat
    /**/

    /*
    * Downstream AXI Channel Subordinates 
    */
    val uAW     = NCBDownstreamAW(uTransactionAgeMatrix,
                                  uTransactionQueue)
        
    val uW      = NCBDownstreamW(uTransactionQueue,
                                 uTransactionPayload,
                                 uAW)
    
    val uB      = NCBDownstreamB(uTransactionQueue,
                                 uW)

    val uAR     = NCBDownstreamAR(uTransactionAgeMatrix,
                                  uTransactionQueue)

    val uR      = NCBDownstreamR(uTransactionQueue,
                                 uTransactionPayload,
                                 uAR)
    
    io.axi.aw <> uAW.io.aw
    io.axi.w  <> uW .io.w
    io.axi.b  <> uB .io.b
    io.axi.ar <> uAR.io.ar
    io.axi.r  <> uR .io.r
    /**/


    // debug signals
    /*
    * Port I/O: Debug
    * 
    * @io output    valid   : Debug Valid, asserted on any submodule debug signal asserted.
    * @io output    reason  : Debug Valid Reason.
    */
    @DebugSignal
    val debug   = IO(new Bundle {
        val valid   = Output(Bool())
        val reason  = Output(new Bundle {
            val orderAddressCAM         = chiselTypeOf(uOrderAddressCAM.debug)
            val orderRequestCAM         = chiselTypeOf(uOrderRequestCAM.debug)
            val transactionFreeList     = chiselTypeOf(uTransactionFreeList.debug)
            val transactionQueue        = chiselTypeOf(uTransactionQueue.debug)
            val transactionPayload      = chiselTypeOf(uTransactionPayload.debug)
            val chiRXREQ                = chiselTypeOf(uRXREQ.debug)
            val chiRXDAT                = chiselTypeOf(uRXDAT.debug)
            val chiTXRSP                = chiselTypeOf(uTXRSP.debug)
            val chiTXDAT                = chiselTypeOf(uTXDAT.debug)
            val axiB                    = chiselTypeOf(uB.debug)
            val axiR                    = chiselTypeOf(uR.debug)
        })
    })

    dontTouch(debug)

    debug.valid := debug.reason.asUInt.orR

    debug.reason.orderAddressCAM        := uOrderAddressCAM.debug
    debug.reason.orderRequestCAM        := uOrderRequestCAM.debug
    debug.reason.transactionFreeList    := uTransactionFreeList.debug
    debug.reason.transactionQueue       := uTransactionQueue.debug
    debug.reason.transactionPayload     := uTransactionPayload.debug
    debug.reason.chiRXREQ               := uRXREQ.debug
    debug.reason.chiRXDAT               := uRXDAT.debug
    debug.reason.chiTXRSP               := uTXRSP.debug
    debug.reason.chiTXDAT               := uTXDAT.debug
    debug.reason.axiB                   := uB.debug
    debug.reason.axiR                   := uR.debug
}