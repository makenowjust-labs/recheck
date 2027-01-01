package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.fuzz.Measurer.Measurement

/** Candidate is a string whose steps grow more than linearly, with the measurement telling it. */
private[fuzz] final case class Candidate(str: FString, measurement: Measurement):

  /** The degree of the growth. */
  def degree: Int = measurement.growth.degree

  /** The repeat count of the string after the measured ones, on which the run of an exponential growth stops. */
  def nextCount: Int = if str.isConstant then str.n else measurement.last + 1
