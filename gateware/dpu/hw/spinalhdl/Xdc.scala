package loopback

import spinal.core._
import spinal.core.ClockDomain.FixedFrequency
import spinal.lib.eda.{TimingExtractor, TimingExtractorListener}
import spinal.lib.AnalysisUtils
import spinal.core.internals.{AssertStatement, AssignmentStatement, BaseNode, Statement, SwitchStatement, WhenStatement}

import java.io.{File, PrintWriter}
import scala.language.postfixOps
import scala.collection.mutable

object TimingExtractorCustom {
  def apply[C <: Component](report : SpinalReport[C], listener : TimingExtractorListener): Unit = apply(report.toplevel, listener)
  def apply(top : Component, listener : TimingExtractorListener): Unit = {
    val cds = mutable.LinkedHashSet[ClockDomain]()
    val clks = mutable.LinkedHashMap[Bool, mutable.LinkedHashSet[ClockDomain]]()
    top.walkComponents{ c =>
      c.dslBody.walkStatements{ s =>
        clockDomainOptionOf(s) match {
          case Some(cd) => cds += cd //clks.getOrElseUpdate(cd.clock, mutable.LinkedHashSet[ClockDomain]()) += cd
          case None =>
        }
      }
    }
    for(cd <- cds){
      val clock = AnalysisUtils.solveCombDriver(cd.clock)
      clks.getOrElseUpdate(clock, mutable.LinkedHashSet[ClockDomain]()) += cd
    }
    for((clock, cds) <- clks){
      val frequencies = mutable.LinkedHashSet[ClockDomain.ClockFrequency]()
      frequencies ++= cds.map(_.frequency)
      if(frequencies.size > 1) {
        val filtred = frequencies.filter(!_.isInstanceOf[ClockDomain.UnknownFrequency])
        frequencies.clear(); frequencies ++= filtred
      }
      assert(frequencies.size == 1)
      listener.writeClock(clock, frequencies.head)
    }
    top.walkComponents(cc => cc.dslBody.walkStatements{
      case s: SpinalTagReady => s.foreachTag{
        case tag: crossClockFalsePath =>
          crossClockFalsePath(s, tag, listener)
        case tag: crossClockMaxDelay =>
          crossClockMaxDelay(s, tag, listener)
        case _ =>
      }
      case _ =>
    })
    top.getAllIo.foreach {
      // TODO: need a separate tag (ClockInputDelayTag?):
      //  - find tag on any wire
      //  - verify that it comes directly from input port
      //  - write input delay for the input port with this tag
      case bt if bt.isInput => listener.writeInputDelay(bt)
      case bt if bt.isOutput => listener.writeOutputDelay(bt)
    }
    listener.close()
  }

  def clockDomainOf(that : Any) : ClockDomain = that match{
    case bt : BaseType if bt.isReg => bt.clockDomain
    case bt : BaseType if bt.isComb => bt.getTag(classOf[ClockDomainTag]) match {
      case Some(tag) => tag.clockDomain
    }
    case p : MemReadSync => p.clockDomain
  }
  def clockDomainOptionOf(that : Any) : Option[ClockDomain] = that match{
    case s : AssignmentStatement => None
    case bt : BaseType if bt.isReg => Some(bt.clockDomain)
    case bt : BaseType if bt.isComb => bt.getTag(classOf[ClockDomainTag]) match {
      case Some(tag) => Some(tag.clockDomain)
      case _ => None
    }
    case bt : BaseType => None
    case s : WhenStatement => None
    case s : SwitchStatement => None
    case s : Mem[_] => None
    case p : MemReadSync => Some(p.clockDomain)
    case p : MemReadWrite => Some(p.clockDomain)
    case p : MemWrite => Some(p.clockDomain)
    case p : AssertStatement => Some(p.clockDomain)
  }

  def isCrossClock(target : Statement, source : Any): Boolean = {
    target match {
        // https://github.com/spinalhdl/spinalhdl/issues/1782
        case p: MemReadSync => false
        case _ => {
            val cdTarget = clockDomainOf(target)
            val cdSource = clockDomainOf(source)
            if(cdTarget == null || cdSource == null) return true
            !ClockDomain.areSynchronous(cdTarget, cdSource)
        }
    }
  }

  def crossClockMaxDelay(target: Statement, tag: crossClockMaxDelay, listener : TimingExtractorListener): Unit = {
    val sources = mutable.LinkedHashSet[Any]()
    target match {
      case target : BaseType => AnalysisUtils.seekNonCombDrivers (target) (sources.add)
      case target : MemReadSync => {
        AnalysisUtils.seekNonCombDrivers (target) (sources.add)
      }
    }

    if (sources.isEmpty) println(
      s"""
        |!!! No valid source found for $target
        |    while writing a max delay constraint, skipping.  If the target does not have
        |    a non-combinatorial driver in the netlist (register or memory), you need to
        |    mark the driver with a ClockDomainTag.""".stripMargin)
    for(source <- sources; if isCrossClock(target, source)) listener.writeMaxDelay(target, source, tag)
  }

  def crossClockFalsePath(target: Statement, falsePathTag: crossClockFalsePath, listener : TimingExtractorListener): Unit = {
    listener.writeFalsePath(target, falsePathTag)
//    val resetIsDriver = falsePathTag.destType == TimingEndpointType.RESET
//
//    var sources = mutable.LinkedHashSet[Any]()
//    target match {
//      case target : BaseType => {
//        falsePathTag.destType match {
//          case TimingEndpointType.DATA => AnalysisUtils.seekNonCombDrivers(target) (sources.add)
//          case TimingEndpointType.RESET => {
//            assert(target.isReg)
//            if(target.hasInit) {
//              if (target.clockDomain.reset != null) AnalysisUtils.seekNonCombDriversFromSelf(target.clockDomain.reset)(sources.add)
//              if (target.clockDomain.softReset != null) AnalysisUtils.seekNonCombDriversFromSelf(target.clockDomain.softReset)(sources.add)
//            }
//          }
//        }
//      }
//    }

//    if(sources.isEmpty) println(s"??? no source found for $target while writeFalsePath")
//    for(source <- sources; if isCrossClock(target, source)) listener.writeFalsePath(target, source, falsePathTag)
  }
}

class TimingExtractorXdcCustom extends TimingExtractorListener {
  val component = GlobalData.get.phaseContext.topLevel.definitionName
  val outDir = GlobalData.get.phaseContext.config.targetDirectory
  val realFilename = s"$outDir/$component.xdc"
  val writer = new PrintWriter(new File(realFilename))

  val oocFilename = s"$outDir/${component}_ooc.xdc"
  val oocWriter = new PrintWriter(new File(oocFilename))

  val regMatch = """_reg(\\\[.*\\\])?"""

  def findDriverCell(s: Any, destVar: String = "source"): String =
    // TODO: Only use direct port for toplevel
    s"""set_property KEEP true [get_nets "${pathOf(s)}"]
       |set net [get_nets "${pathOf(s)}"]
       |set source_pins [get_pins -of_objects $$net -filter {IS_LEAF && DIRECTION == OUT}]
       |set $destVar [get_cells -of_objects $$source_pins]
       |""".stripMargin
    // s"""set $destVar [get_ports "$s"]
    //    |""".stripMargin

  def findClockPeriod(signal: Any, destVar: String = "clk_period"): String = {
    s"""set clk_pin [get_pins -regexp "${pathOf(signal)}$regMatch/C"]
       |set clk [get_clocks -include_generated_clocks -of $$clk_pin]
       |set $destVar [get_property -min PERIOD $$clk]""".stripMargin
  }

  def pathOf(that: Any): String = that match {
    case bt: BaseType => bt.getRtlPath()
  }

  // see https://docs.xilinx.com/r/en-US/ug835-vivado-tcl-commands/set_false_path
  def writeFalsePath(target: Any, falsePathTag: crossClockFalsePath): Unit = {
    val resetIsDriver = falsePathTag.destType == TimingEndpointType.RESET

    if (falsePathTag.source.isEmpty) {
      println(
        s"""
           |!!! No valid source found for $target
           |    while writing a false path constraint, omitting the -from selector.  To include
           |    the selector, you need to specify source= in the crossClockFalsePath tag.""".stripMargin)
    }
    val sourceLocator = falsePathTag.source.map { s =>
      findDriverCell(s)
    }.getOrElse("")
    val sourceOption = falsePathTag.source.map { _ => " -from $source" } getOrElse ""
    val quiet = if (resetIsDriver) " -quiet" else ""
    val pinName = if (resetIsDriver) "(PRE|CLR|S|R)" else "D"

    writer.write(
      s"""
         |# False path: ${falsePathTag.source.getOrElse("[no source specified]")} -> $target
$sourceLocator|set_false_path$quiet$sourceOption -to [get_pins -regexp "${pathOf(target)}$regMatch/$pinName"]
         |""".stripMargin)
  }

  // see https://docs.xilinx.com/r/en-US/ug835-vivado-tcl-commands/set_max_delay
  // and https://docs.xilinx.com/r/en-US/ug835-vivado-tcl-commands/set_bus_skew
  def writeMaxDelay(target: Any, source: Any, tag: crossClockMaxDelay): Unit = {
    // XXX: we cannot rely on the clock domain names since the toplevel does not have keep_hierarchy;
    //      must locate the clocks from the clock pins (*_reg/C) of the nets
    val sourceClockLocator = if (!tag.useTargetClock) findClockPeriod(source, "src_clk_period") else ""
    val maxDelay = f"expr {${tag.cycles} * $$${if (tag.useTargetClock) "dst_clk_period" else "src_clk_period"}}"
    writer.write(
      s"""
         |# Max delay path: $source -> $target
$sourceClockLocator
         |${findClockPeriod(target, "dst_clk_period")}
         |set src  [get_cells -regexp "${pathOf(source)}$regMatch"]
         |set dest [get_pins  -regexp "${pathOf(target)}$regMatch/D"]
         |set_max_delay -from $$src -to $$dest [$maxDelay] -datapath_only
         |set_bus_skew  -from $$src -to $$dest $$dst_clk_period
         |""".stripMargin)
  }

  def writeClock(clock: Bool, frequency: ClockDomain.ClockFrequency): Unit = {
    val name = clock.getName()
    val freqNanos = frequency match {
      case FixedFrequency(freq) => freq.toTime / (1 ns)
      case _ => BigDecimal(1)
    }
    oocWriter.write(
      s"""
         |# Clock definition: $name
         |create_clock -period $freqNanos -name $name [get_ports $name]
         |""".stripMargin)
  }

  def writeInputDelay(bt: BaseType): Unit = {
    // println(s"TimingExtractorXdc.writeInputDelay not implemented yet")
  }

  def writeOutputDelay(bt: BaseType): Unit = {
    // println(s"TimingExtractorXdc.writeOutputDelay not implemented yet")
  }

  def close(): Unit = {
    writer.close()
    oocWriter.close()
  }
}