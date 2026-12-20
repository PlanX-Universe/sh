package org.planx.sh.utility

import java.lang.management.{ManagementFactory, MemoryType}
import scala.jdk.CollectionConverters._

/** Resource use of one phase (parsing or planning), measured on the thread that runs it.
  *
  * @param wallMs         elapsed time from a monotonic clock (System.nanoTime), in ms
  * @param cpuMs          CPU time of the measuring thread, in ms; -1 when the JVM does not provide it
  * @param allocatedBytes bytes allocated by the measuring thread; -1 when not provided
  * @param peakHeapBytes  sum of the heap pools' peak usage during the phase (pools reset at the start);
  *                       it includes garbage that has not been collected yet
  * @param gcCount        garbage collections during the phase (all collectors, all threads)
  * @param gcTimeMs       time spent in those collections, in ms
  */
case class Measurement(wallMs: Double, cpuMs: Double, allocatedBytes: Long, peakHeapBytes: Long, gcCount: Long, gcTimeMs: Long)

object Measurement {
  private val threads = ManagementFactory.getThreadMXBean
  private val sunThreads: Option[com.sun.management.ThreadMXBean] = threads match {
    case t: com.sun.management.ThreadMXBean if t.isThreadAllocatedMemorySupported =>
      if (!t.isThreadAllocatedMemoryEnabled) t.setThreadAllocatedMemoryEnabled(true); Some(t)
    case _ => None
  }
  private def heapPools = ManagementFactory.getMemoryPoolMXBeans.asScala.filter(_.getType == MemoryType.HEAP)
  private def collectors = ManagementFactory.getGarbageCollectorMXBeans.asScala

  private def cpuNanos: Long =
    if (threads.isCurrentThreadCpuTimeSupported) threads.getCurrentThreadCpuTime else -1L
  private def allocated: Long =
    sunThreads.map(_.getThreadAllocatedBytes(Thread.currentThread.getId)).getOrElse(-1L)
  private def gcCount: Long = collectors.map(c => math.max(c.getCollectionCount, 0L)).sum
  private def gcTime: Long = collectors.map(c => math.max(c.getCollectionTime, 0L)).sum

  /** A measurement in progress; `stop` must be called on the thread that called `start`. */
  final class Running private[Measurement] (wall0: Long, cpu0: Long, alloc0: Long, gcCount0: Long, gcTime0: Long) {
    def stop(): Measurement = {
      val wall = System.nanoTime - wall0
      val cpu = cpuNanos
      val alloc = allocated
      Measurement(
        wallMs = wall / 1e6,
        cpuMs = if (cpu < 0 || cpu0 < 0) -1 else (cpu - cpu0) / 1e6,
        allocatedBytes = if (alloc < 0 || alloc0 < 0) -1 else alloc - alloc0,
        peakHeapBytes = heapPools.map(_.getPeakUsage.getUsed).sum,
        gcCount = gcCount - gcCount0,
        gcTimeMs = gcTime - gcTime0)
    }
  }

  def start(): Running = {
    heapPools.foreach(_.resetPeakUsage())
    new Running(System.nanoTime, cpuNanos, allocated, gcCount, gcTime)
  }

  /** CPU time of the whole JVM process so far (all threads, including GC and JIT), in ms; -1 if not provided. */
  def processCpuMs: Double = ManagementFactory.getOperatingSystemMXBean match {
    case os: com.sun.management.OperatingSystemMXBean => os.getProcessCpuTime / 1e6
    case _ => -1
  }
}
