package vexiiriscv.memory

import spinal.core._
import spinal.core.fiber.Retainer
import spinal.lib._
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin._
import vexiiriscv.Global
import vexiiriscv.Global._
import vexiiriscv.riscv.Riscv

import scala.collection.mutable.ArrayBuffer

trait AddressTranslationPortUsage
object AddressTranslationPortUsage{
  object FETCH extends AddressTranslationPortUsage
  object LOAD_STORE extends AddressTranslationPortUsage
  object IMPLICIT_LOAD extends AddressTranslationPortUsage
}

case class AddressTranslationRefillCmdPerm() extends Bundle{
  val read = Bool()
  val write = Bool()
  val execute = Bool()
}

case class AddressTranslationRefillCmd(storageWidth : Int) extends Bundle{
  val address = MIXED_ADDRESS()
  /*
   * For first-stage MMU:
   *    false : this request is a one-stage translation.
   *    true  : this request is a two-stage translation.
   *
   * For shadow (second-stage) MMU
   *    false : this request is for explicit memory access.
   *    true  : this request is for implicit memory access.
   */
  val indirect = Bool()
  val storageId = UInt(storageWidth bits)
  val storageEnable = Bool()

  /*
   * This is used to track translation requrest from HLV/HSV.
   * This signal is only valid for first-stage MMU, for second-stage
   * MMU, it will be always false.
   */
  val forceGuest = Bool()

  val permission = AddressTranslationRefillCmdPerm()
}

case class AddressTranslationRefillRsp(physicalWidth: Int) extends Bundle{
  val pageFault, accessFault, guestFault = Bool()

  val bypass = Bool()

  val ae_ptw = Bool()
  val ae_final = Bool()

  val pf  = Bool()
  val gf  = Bool()
  val hr  = Bool()
  val hw  = Bool()
  val hx  = Bool()

  val pte = new Bundle{
    val ppn =  UInt(physicalWidth - 12 bits)
    val flags = MmuEntryFlags()
  }

  val address = UInt(MIDDLE_WIDTH bits)

  val level = UInt(2 bits)
}

/**
 * Interface used by the TrapPlugin to ask the MMU's page walker to do work
 */
case class AddressTranslationRefill(storageWidth : Int, physicalWidth: Int) extends Bundle{
  val cmd = Stream(AddressTranslationRefillCmd(storageWidth))
  val rsp = Stream(AddressTranslationRefillRsp(physicalWidth))

  cmd.payload.setName("bits")
  rsp.payload.setName("bits")
}

case class AddressTranslationInvalidationParam(
  idWidth: Int = 0,
  requestAddress: Boolean = false,
  requestGuest: Boolean = false
)

case class AddressTranslationInvalidationCmd(p: AddressTranslationInvalidationParam) extends Bundle {
  def withAnyId = p.idWidth > 0
  def withAnyAddress = p.requestAddress

  val hartId = HART_ID()
  val address = p.requestAddress generate MIXED_ADDRESS()
  val guest = p.requestGuest generate Bool()
  val anyAddress = p.requestAddress generate Bool()

  /* For both VMID/ASID */
  val id = Bits(p.idWidth bits)
  val anyId = withAnyId generate Bool()
  /* For reset */
  val force = Bool()
}

/**
 * Used by the TrapPlugin to ask the MmuPlugin to invalidate its TLB (on SFENCE.VMA)
 */
case class AddressTranslationInvalidation(p: AddressTranslationInvalidationParam) extends Bundle {
  val cmd = Stream(AddressTranslationInvalidationCmd(p))
}

/**
 * Implemented by the MmuPlugin, allows other plugins to create new address translation interfaces
 */
trait AddressTranslationService extends Area {
  def isShadowMmu : Boolean
  def mayNeedRedo : Boolean
  val storageLock = Retainer()
  val portsLock = Retainer()
  def newStorage(pAny: Any, pmuEventId : Int): Any
  def getStorageId(s : Any) : Int
  def getStorageIdWidth() : Int
  def getSignExtension(kind : AddressTranslationPortUsage, rawAddress : UInt) : Bool
  def getInvalidationPortParam : AddressTranslationInvalidationParam
  def getPhysicalWidth: Int

  val regionRetainer = Retainer()

  // New Address translation interfaces are directly bound into a provided pipeline (nodes)
  def newTranslationPort(nodes: Seq[NodeBaseApi],
                         req: AddressTranslationReq,
                         usage: AddressTranslationPortUsage,
                         portSpec: Any,
                         storageSpec: Any): AddressTranslationRsp

  def newTranslationAccess(usage: AddressTranslationPortUsage,
                           portSpec: Any,
                           storageSpec: Any): AddressTranslationAccess

  val refillPorts = ArrayBuffer[AddressTranslationRefill]()
  def newRefillPort() = refillPorts.addRet(AddressTranslationRefill(getStorageIdWidth(), getPhysicalWidth))

  val invalidationPorts = ArrayBuffer[AddressTranslationInvalidation]()
  def newInvalidationPort() = invalidationPorts.addRet(AddressTranslationInvalidation(getInvalidationPortParam))
}

case class AddressTranslationReq(
  PRE_ADDRESS: Payload[UInt],
  LOAD: Payload[Bool],
  STORE: Payload[Bool],
  EXECUTE: Payload[Bool],
  FORCE_GUEST: Payload[Bool],
  FORCE_PHYSICAL: Payload[Bool]
)

class AddressTranslationRsp(s : AddressTranslationService, val physicalWidth: Int, val wayCount : Int) extends Area {
  val keys = new Area {
    // setName("MMU")
    val TRANSLATED = Payload(UInt(physicalWidth bits))
    val HAZARD = Payload(Bool())
    val REFILL = Payload(Bool())
    val PAGE_FAULT = Payload(Bool())
    val ACCESS_FAULT = Payload(Bool())
    val WAYS_OH  = Payload(Bits(wayCount bits))
    val WAYS_PHYSICAL  = Payload(Vec.fill(wayCount)(UInt(physicalWidth bits)))
    val BYPASS_TRANSLATION = Payload(Bool())
    val ADDRESS_EXTENSION = Payload(Bool())
  }
}

case class AddressTranslationAccessCmd() extends Bundle {
  val address = MIXED_ADDRESS()
  val load = Bool()
  val store = Bool()
  val execute = Bool()
  val forceGuest = Bool()
  val forcePhysical = Bool()
}

case class AddressTranslationAccessRsp() extends Bundle {
  val translated = PHYSICAL_ADDRESS()
  val hazard = Bool()
  val refill = Bool()
  val pageFault = Bool()
  val accessFault = Bool()
  val bypassTranslation = Bool()
  val addressExtension = Bool()
}

case class AddressTranslationAccess() extends Bundle {
  val cmd = Stream(AddressTranslationAccessCmd())
  val rsp = Stream(AddressTranslationAccessRsp())
}

trait PmpService extends Area {
  val portsLock = Retainer()
  def createPmpPort(nodes: Seq[NodeBaseApi],
                    physicalAddress: Payload[UInt],
                    forceCheck: NodeBaseApi => Bool,
                    read: NodeBaseApi => Bool,
                    write: NodeBaseApi => Bool,
                    execute: NodeBaseApi => Bool,
                    portSpec: Any,
                    storageSpec: Any): PmpRsp
  def getPmpNum() : Int
  def getPmpGranularity(): Int
}

class PmpRsp extends Area{
  val ACCESS_FAULT = Payload(Bool())
}



trait DBusAccessService{
  def accessRefillCount : Int
  def accessWake: Bits
  def newDBusAccess() : DBusAccess = dbusAccesses.addRet(new DBusAccess(accessRefillCount))
  val dbusAccesses = ArrayBuffer[DBusAccess]()
  val accessRetainer = Retainer()
}

case class DBusAccess(refillCount : Int) extends Bundle {
  val cmd = Stream(DBusAccessCmd())
  val rsp = Flow(DBusAccessRsp(refillCount))
}

case class DBusAccessCmd() extends Bundle {
  val address = Global.PHYSICAL_ADDRESS()
  val size = UInt(2 bits)
}

case class DBusAccessRsp(refillCount : Int) extends Bundle {
  val data = Bits(Riscv.XLEN bits)
  val error = Bool()
  val redo = Bool()
  val waitSlot = Bits(refillCount bits)
  val waitAny  = Bool()
}

/*
 * Two-stage translation abstract
 */
trait TranslatedDBusAccessService{
  def newDBusAccess(requestGuest: Boolean, physicalWidth: Int) : TranslatedDBusAccess = dbusAccesses.addRet(new TranslatedDBusAccess(requestGuest, physicalWidth))
  val dbusAccesses = ArrayBuffer[TranslatedDBusAccess]()
  val accessRetainer = Retainer()
}

case class TranslatedDBusAccess(requestGuest : Boolean, physicalWidth: Int) extends Bundle {
  val cmd = Stream(TranslatedDBusAccessCmd(requestGuest, physicalWidth))
  val rsp = Flow(TranslatedDBusAccessRsp())
}

case class TranslatedDBusAccessCmd(requestGuest : Boolean, physicalWidth: Int) extends Bundle {
  val address = UInt(physicalWidth bits)
  val guest = requestGuest generate Bool()
  val size = UInt(2 bits)
}

case class TranslatedDBusAccessRsp() extends Bundle {
  val data = Bits(Riscv.XLEN bits)
  val error = Bits(2 bits)
}
