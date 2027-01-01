package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.fuzz.Measurer.Measurement

/** Candidate is a string whose steps grow more than linearly, with the measurement telling it. */
private[fuzz] final case class Candidate(str: FString, measurement: Measurement):

  /** The degree of the growth. */
  def degree: Int = measurement.growth.degree
