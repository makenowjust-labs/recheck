package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.recheck.vm.Program
import codes.quine.labs.recheck.vm.ProgramBuilder
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** FuzzProgram is a program wrapper for fuzzing. */
final case class FuzzProgram(program: Program, alphabet: PatternAlphabet, parts: Set[UString]):

  /** Returns the acceleration of the VM in the mode, which is off where the program does not allow memoization. */
  def accelerationOf( /* Parameters: */ accelerationMode: AccelerationMode): Acceleration = accelerationMode match
    case AccelerationMode.Auto if program.meta.allowsMemoization && program.meta.hasRef => Acceleration.Delayed
    case _ => accelerationOnAttackOf(accelerationMode)

  /** Returns the acceleration of the VM in the mode on a run that confirms an attack string. */
  def accelerationOnAttackOf( /* Parameters: */ accelerationMode: AccelerationMode): Acceleration =
    accelerationMode match
      case AccelerationMode.Auto | AccelerationMode.On if program.meta.allowsMemoization => Acceleration.On
      case _                                                                             => Acceleration.Off

  /** Returns the characters that represent the alphabet. */
  def charsOf( /* Parameters: */ alphabetRepresentative: AlphabetRepresentative): Seq[UChar] =
    alphabet.pairs.map((set, _) => alphabetRepresentative.of(set)).distinct

object FuzzProgram:

  /** Builds a program from the pattern, which runs as the engine of its dialect. */
  def from(ir: IRPattern)(using ctx: Context): FuzzProgram =
    ctx.interrupt:
      FuzzProgram(ProgramBuilder.build(ir, true), PatternAlphabet.of(ir), ir.parts)
