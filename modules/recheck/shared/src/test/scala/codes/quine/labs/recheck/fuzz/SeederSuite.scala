package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.Complexity

class SeederSuite extends munit.FunSuite with FuzzHelper:

  test("Seeder#witnessSeed"):
    val ir = parse("^a*$")
    assertEquals(seederOf(ir, runnerOf(ir)).witnessSeed(), Seq.empty)
    val seeder = seederOf(ir, runnerOf(ir), Some(Seq(Complexity.Polynomial(3, witness))))
    assertEquals(seeder.witnessSeed().map(_.seq).distinct, Seq(repeatOf('a', 1).seq))

  test("Seeder#analysisSeed"):
    val ir = parse("^a*$")
    val seeder = seederOf(ir, runnerOf(ir), Some(Seq(Complexity.Polynomial(3, witness))))
    val witnessSeed = seeder.witnessSeed()
    val analysisSeed = seeder.analysisSeed(Seq.empty)
    assert(analysisSeed.nonEmpty)
    // The seeds of the witnesses are not computed again.
    assertEquals(seeder.analysisSeed(witnessSeed).toSet, analysisSeed.toSet -- witnessSeed)
    assertEquals(seeder.analysisSeed(analysisSeed), Seq.empty)
