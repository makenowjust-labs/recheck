package codes.quine.labs.recheck.vm

import scala.language.implicitConversions

import codes.quine.labs.recheck.vm.Inst.AssertKind
import codes.quine.labs.recheck.vm.Inst.ReadKind
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.IRBackReferenceChoice
import codes.quine.labs.resyntax.ir.IRBackReferenceFolding
import codes.quine.labs.resyntax.ir.IRBackReferenceSemantics
import codes.quine.labs.resyntax.ir.IRCaseEquivalence
import codes.quine.labs.resyntax.ir.IRLineBeginAtEnd
import codes.quine.labs.resyntax.ir.IRLookBehindStartRange
import codes.quine.labs.resyntax.ir.IRWordMarkSet

class InstSuite extends munit.FunSuite:

  val Word: CharSet =
    CharSet.union(Seq(CharSet.range('0', '9'), CharSet.range('A', 'Z'), CharSet.single('_'), CharSet.range('a', 'z')))

  test("Inst#toString"):
    assertEquals(Inst.Ok.toString, "ok")
    assertEquals(Inst.Jmp(Label("x", 0)).toString, "jmp #x@0")
    assertEquals(Inst.Try(Label("x", 0), Label("y", 1)).toString, "try #x@0 #y@1")
    assertEquals(
      Inst.TryLA(Inst.Read(ReadKind.Char('a'), None), Label("x", 0), Label("y", 1)).toString,
      "try-la (char 0x61) #x@0 #y@1"
    )
    assertEquals(
      Inst.TryLB(Inst.ReadBack(ReadKind.Char('a'), None), Label("x", 0), Label("y", 1)).toString,
      "try-lb (char 0x61) #x@0 #y@1"
    )
    assertEquals(Inst.Cmp(CounterReg(0), 1, Label("x", 2), Label("y", 3)).toString, "cmp %0 1 #x@2 #y@3")
    assertEquals(Inst.Rollback.toString, "rollback")
    assertEquals(Inst.Commit.toString, "commit")
    assertEquals(Inst.Fail.toString, "fail")
    assertEquals(Inst.Tx(Label("x", 0), None, None).toString, "tx #x@0 FAIL FAIL")
    assertEquals(Inst.Tx(Label("x", 0), Some(Label("y", 1)), None).toString, "tx #x@0 #y@1 FAIL")
    assertEquals(Inst.Tx(Label("x", 0), None, Some(Label("y", 1))).toString, "tx #x@0 FAIL #y@1")
    assertEquals(Inst.SetCanary(CanaryReg(0), false).toString, "set_canary %%0")
    assertEquals(Inst.SetCanary(CanaryReg(0), true).toString, "set_canary %%0 captures")
    assertEquals(Inst.RejectEmptyIteration(CanaryReg(0)).toString, "reject_empty_iteration %%0")
    assertEquals(Inst.Reset(CounterReg(0)).toString, "reset %0")
    assertEquals(Inst.Inc(CounterReg(0)).toString, "inc %0")
    assertEquals(Inst.Assert(AssertKind.InputBegin).toString, "assert input_begin")
    assertEquals(Inst.Read(ReadKind.Char('a'), None).toString, "read char 0x61")
    assertEquals(Inst.Read(ReadKind.Char('a'), Some(SourceLocation(0, 1))).toString, "read char 0x61 ; 0-1")
    assertEquals(Inst.ReadRepeat(ReadKind.Char('a'), 2, None).toString, "read_repeat char 0x61{2}")
    assertEquals(
      Inst.ReadRepeat(ReadKind.Char('a'), 2, Some(SourceLocation(0, 4))).toString,
      "read_repeat char 0x61{2} ; 0-4"
    )
    assertEquals(
      Inst.TryReadRepeat(ReadKind.Char('a'), 3, None, Label("x", 0), Label("y", 1)).toString,
      "try-read-repeat (char 0x61){0,3} #x@0 #y@1"
    )
    assertEquals(Inst.ReadBack(ReadKind.Char('a'), None).toString, "read_back char 0x61")
    assertEquals(Inst.ReadBack(ReadKind.Char('a'), Some(SourceLocation(0, 1))).toString, "read_back char 0x61 ; 0-1")
    assertEquals(Inst.CapOpen(0).toString, "cap_open 0")
    assertEquals(Inst.MatchReset.toString, "match_reset")
    assertEquals(Inst.CapBegin(1, 2).toString, "cap_begin 1 2")
    assertEquals(Inst.CapEnd(1, 2).toString, "cap_end 1 2")
    assertEquals(Inst.CapReset(0, 1).toString, "cap_reset 0 1")
    assertEquals(Inst.CapExpire(1).toString, "cap_expire 1")
    assertEquals(Inst.CapKeep.toString, "cap_keep")
    assertEquals(Inst.CapHold(1, 2).toString, "cap_hold 1 2")
    assertEquals(Inst.CmpCanary(CanaryReg(0), Label("x", 0), Label("y", 1)).toString, "cmp_canary %%0 #x@0 #y@1")
    assertEquals(
      Inst.StepBack(CounterReg(0), IRLookBehindStartRange(1, 2), Label("x", 0)).toString,
      "step_back %0 IRLookBehindStartRange(1,2) #x@0"
    )
    assertEquals(Inst.Assert(AssertKind.LookBehindEnd(CounterReg(0))).toString, "assert look_behind_end %0")
    assertEquals(
      Inst.Tx(Label("x", 0), None, Some(Label("y", 1)), Some(Inst.Barrier.Assertion(Some(2)))).toString,
      "tx #x@0 FAIL #y@1 ; assertion 2"
    )
    assertEquals(
      Inst.TryBarrier(Label("x", 0), Label("y", 1), Inst.Barrier.Search).toString,
      "try_barrier #x@0 #y@1 ; search"
    )
    assertEquals(
      Inst.TryBarrier(Label("x", 0), Label("y", 1), Inst.Barrier.Then(1)).toString,
      "try_barrier #x@0 #y@1 ; then 1"
    )
    assertEquals(Inst.Leave.toString, "leave")
    assertEquals(Inst.IfCap(Seq(1, 2), Label("x", 0), Label("y", 1)).toString, "if_cap 1,2 #x@0 #y@1")
    assertEquals(Inst.Mark("x").toString, "mark x")
    assertEquals(Inst.Verb(Inst.VerbKind.Commit).toString, "verb commit")
    assertEquals(Inst.Verb(Inst.VerbKind.Prune).toString, "verb prune")
    assertEquals(Inst.Verb(Inst.VerbKind.Skip(None)).toString, "verb skip")
    assertEquals(Inst.Verb(Inst.VerbKind.Skip(Some("x"))).toString, "verb skip x")
    assertEquals(Inst.Verb(Inst.VerbKind.Then(None)).toString, "verb then")
    assertEquals(Inst.Verb(Inst.VerbKind.Then(Some(1))).toString, "verb then 1")
    assertEquals(Inst.Verb(Inst.VerbKind.Mark("x")).toString, "verb mark x")
    assertEquals(Inst.RejectEmpty(false).toString, "reject_empty")
    assertEquals(Inst.RejectEmpty(true).toString, "reject_empty at_start")
    assertEquals(Inst.TxDrop.toString, "tx_drop")

  test("Inst.Terminator#successors"):
    assertEquals(Inst.Ok.successors, Set.empty[Label])
    assertEquals(Inst.Jmp(Label("x", 0)).successors, Set(Label("x", 0)))
    assertEquals(Inst.Try(Label("x", 0), Label("y", 1)).successors, Set(Label("x", 0), Label("y", 1)))
    assertEquals(
      Inst.TryLA(Inst.Read(ReadKind.Char('a'), None), Label("x", 0), Label("y", 1)).successors,
      Set(Label("x", 0), Label("y", 1))
    )
    assertEquals(
      Inst.TryLB(Inst.ReadBack(ReadKind.Char('a'), None), Label("x", 0), Label("y", 1)).successors,
      Set(Label("x", 0), Label("y", 1))
    )
    assertEquals(Inst.Cmp(CounterReg(0), 1, Label("x", 2), Label("y", 3)).successors, Set(Label("x", 2), Label("y", 3)))
    assertEquals(Inst.Rollback.successors, Set.empty[Label])
    assertEquals(Inst.Commit.successors, Set.empty[Label])
    assertEquals(Inst.Fail.successors, Set.empty[Label])
    assertEquals(Inst.Tx(Label("x", 0), None, None).successors, Set(Label("x", 0)))
    assertEquals(Inst.Tx(Label("x", 0), Some(Label("y", 1)), None).successors, Set(Label("x", 0), Label("y", 1)))
    assertEquals(Inst.Tx(Label("x", 0), None, Some(Label("y", 1))).successors, Set(Label("x", 0), Label("y", 1)))
    assertEquals(
      Inst.TryBarrier(Label("x", 0), Label("y", 1), Inst.Barrier.Search).successors,
      Set(Label("x", 0), Label("y", 1))
    )
    assertEquals(Inst.Leave.successors, Set.empty[Label])
    assertEquals(Inst.IfCap(Seq(1), Label("x", 0), Label("y", 1)).successors, Set(Label("x", 0), Label("y", 1)))

  test("Inst.AssertKind#toString"):
    assertEquals(AssertKind.WordBoundary(Word).toString, "word_boundary")
    assertEquals(AssertKind.WordBoundaryNot(Word).toString, "word_boundary_not")
    assertEquals(
      AssertKind.LineBegin(LineTerminatorSet.JavaScript, IRLineBeginAtEnd.AfterTerminator).toString,
      "line_begin"
    )
    assertEquals(AssertKind.LineEnd(LineTerminatorSet.JavaScript).toString, "line_end")
    assertEquals(AssertKind.InputBegin.toString, "input_begin")
    assertEquals(AssertKind.InputEnd.toString, "input_end")
    assertEquals(AssertKind.SearchBegin.toString, "search_begin")
    assertEquals(AssertKind.ChompInputEnd(LineTerminatorSet.LF).toString, "chomp_input_end")
    val marks = IRWordMarkSet(CharSet.single(0x300), CharSet.single(0x300), Word)
    assertEquals(AssertKind.MarkWordBoundary(Word, marks).toString, "mark_word_boundary")
    assertEquals(AssertKind.MarkWordBoundaryNot(Word, marks).toString, "mark_word_boundary_not")
    assertEquals(AssertKind.NotBetweenCRLF.toString, "not_between_crlf")

  test("Inst.ReadKind#toString"):
    assertEquals(ReadKind.Any.toString, "any")
    assertEquals(ReadKind.Char('a').toString, "char 0x61")
    assertEquals(ReadKind.Class(Word).toString, "class CharSet(0x30-0x39, 0x41-0x5A, 0x5F, 0x61-0x7A)")
    assertEquals(ReadKind.ClassNot(Word).toString, "class_not CharSet(0x30-0x39, 0x41-0x5A, 0x5F, 0x61-0x7A)")
    val semantics = IRBackReferenceSemantics(true, IRBackReferenceChoice.FirstSet)
    assertEquals(
      ReadKind.Ref(Seq(0), semantics, IRCaseEquivalence.Identity, IRBackReferenceFolding.Simple).toString,
      "ref 0"
    )
    assertEquals(
      ReadKind.Ref(Seq(1, 2), semantics, IRCaseEquivalence.JavaASCII, IRBackReferenceFolding.Simple).toString,
      "ref 1,2 ignore_case"
    )
