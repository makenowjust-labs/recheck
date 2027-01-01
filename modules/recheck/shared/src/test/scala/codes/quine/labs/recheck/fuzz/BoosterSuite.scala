package codes.quine.labs.recheck
package fuzz

class BoosterSuite extends munit.FunSuite with FuzzHelper:

  test("Booster#additionsOf"):
    val ir = parse("^a*b$")
    val seq = IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'))
    val additions = boosterOf(measurerOf(ir, runnerOf(ir)), FuzzProgram.from(ir)).additionsOf(FString(5, seq))
    // A character and its repetition are added at the start and at the end of the repetition.
    assert(additions.contains(FString(1, FString.Wrap('b') +: seq)))
    assert(additions.contains(FString(1, seq :+ FString.Wrap('b'))))
    assert(additions.contains(FString(1, seq ++ IndexedSeq(FString.Repeat(0, 1), FString.Wrap('b')))))
    assertEquals(additions.size, 2 * 2 * FuzzProgram.from(ir).alphabet.pairs.size)

  test("Booster#boost"):
    val ir = parse("\\s*<(\\w+)(?:[^>]+)?>")
    val runner = runnerOf(ir)
    val measurer = measurerOf(ir, runner)
    val booster = boosterOf(measurer, runner.fuzz)
    // The steps of `<{n}0{n}` grow quadratically, where only the last `<` goes on to `\w+`.
    val str =
      FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('<'), FString.Repeat(0, 1), FString.Wrap('0')))
    val candidate = measurer.candidateOf(str, false).get
    assertEquals(degreeOf(candidate.measurement), 2)
    // Without the repetition of `<`, a repetition of a space before it makes the steps cubic.
    val boosted = booster.boost(candidate).get
    assertEquals(degreeOf(boosted.measurement), 3)
    assertEquals(boosted.str.countRepeat, 2)
    // A fingerprint is boosted once.
    assertEquals(booster.boost(candidate), None)
    // No candidate is boosted above the bound of the attacks, nor with `maxBoostIteration` of 0.
    assertEquals(boosterOf(measurer, runner.fuzz, AttackBound(false, 2)).boost(candidate), None)
    assertEquals(boosterOf(measurer, runner.fuzz, maxBoostIteration = 0).boost(candidate), None)
