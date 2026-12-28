package codes.quine.labs.recheck.diagnostics

/** RepeatCount provides the best repetition counts of an attack string. */
object RepeatCount:

  /** Returns the least repetition count whose steps of the complexity reach the limit, on a string of any size. */
  def reaching(
      complexity: AttackComplexity.Vulnerable,
      fixedSize: Int,
      repeatSize: Int,
      // Parameters:
      limit: Int
  ): Int =
    val remainSteps = limit - fixedSize
    complexity match
      case AttackComplexity.Polynomial(degree, _) =>
        val repeatSteps = repeatSize.toDouble / (1 to degree).product
        Math.ceil(Math.pow(remainSteps / repeatSteps, 1 / degree.toDouble)).toInt
      case AttackComplexity.Exponential(_) =>
        Math.ceil(Math.log(remainSteps / repeatSize.toDouble) / Math.log(2)).toInt

  /** Returns the best repetition count of the complexity on the given setting. */
  def of(
      complexity: AttackComplexity.Vulnerable,
      fixedSize: Int,
      repeatSize: Int,
      // Parameters:
      limit: Int,
      maxSize: Int
  ): Int =
    val maxRepeatCount = Math.floor((maxSize - fixedSize) / repeatSize.toDouble).toInt
    reaching(complexity, fixedSize, repeatSize, limit).min(maxRepeatCount)

  /** Returns the best repetition count of polynomial time complexity on the given setting. */
  def polynomial(degree: Int, fixedSize: Int, repeatSize: Int, /* Parameters: */ limit: Int, maxSize: Int): Int =
    of(AttackComplexity.Polynomial(degree, false), fixedSize, repeatSize, limit, maxSize)

  /** Returns the best repetition count of exponential time complexity on the given setting. */
  def exponential(fixedSize: Int, repeatSize: Int, /* Parameters: */ limit: Int, maxSize: Int): Int =
    of(AttackComplexity.Exponential(false), fixedSize, repeatSize, limit, maxSize)
