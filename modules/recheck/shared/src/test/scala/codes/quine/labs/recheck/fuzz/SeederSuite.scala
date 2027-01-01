package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.Context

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

  test("Seeder#analysisSeed: the seeds of the witnesses fill the initial generation"):
    val messages = mutable.Buffer.empty[String]
    given ctx: Context = Context(logger = Some(messages += _))
    val ir = parse("^a*$")
    def seed(maxInitialGenerationSize: Int): Seq[FString] =
      seederOf(ir, runnerOf(ir), maxInitialGenerationSize = maxInitialGenerationSize).analysisSeed(
        Seq(repeatOf('b', 1))
      )
    assertEquals(seed(1), Seq.empty)
    assertEquals(messages.toSeq, Seq.empty)
    assert(seed(2).nonEmpty)
    assert(messages.contains("fuzz: seeding start"))
