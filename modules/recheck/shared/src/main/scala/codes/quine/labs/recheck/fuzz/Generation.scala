package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem

/** Generation is the strings that the next ones are made from, with what their runs cover. */
private[fuzz] final case class Generation(
    minRate: Double,
    traces: IndexedSeq[Trace],
    covered: Set[CoverageItem]
)

private[fuzz] object Generation:

  /** Trace is a summary of the run of a string. */
  final case class Trace(
      str: FString,
      rate: Double,
      steps: Int,
      coverage: Set[CoverageItem]
  )

  /** The generation without strings. */
  val empty: Generation = Generation(0.0, IndexedSeq.empty, Set.empty)
