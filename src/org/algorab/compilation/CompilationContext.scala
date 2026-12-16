package org.algorab.compilation

import io.github.iltotore.iron.assume
import io.github.iltotore.iron.autoRefine
import org.algorab.ast.FunctionId
import org.algorab.ast.InstructionPosition
import org.algorab.ast.Symbol
import org.algorab.ast.SymbolId
import org.algorab.ast.compiled.ClassInfo
import org.algorab.ast.compiled.Function
import org.algorab.ast.compiled.Instruction
import org.algorab.util.SourcePosition
import org.algorab.util.Table
import purelogic.*

//TODO use symbol table:
// - owner is package or root => global
// - own

/**
 * The context used during the compilation phase.
 *
 * @param functions the compiled functions
 * @param globals the definitions marked as global, usually top-level ones, with their owning module
 * @param instructions the current instruction body being produced
 * @param position the position of the next instruction, can be different from `instructions`' size
 */
case class CompilationContext(
    functions: Table[FunctionId, Function],
    classes: Map[SymbolId, ClassInfo],
    implementations: Map[SymbolId, FunctionId],
    globals: Map[SymbolId, SymbolId],
    members: Map[SymbolId, SymbolId],
    instructions: Seq[Instruction],
    position: InstructionPosition
)

object CompilationContext:

  /**
   * The default compilation context.
   * Contains standard symbols.
   */
  val default: CompilationContext = CompilationContext(
    functions = Table(Map.empty, FunctionId(1)),
    classes = Map.empty,
    Map.empty,
    globals = Map(
      SymbolId.UnitTerm -> SymbolId.Invalid,
      SymbolId.ToFloatTerm -> SymbolId.Invalid,
      SymbolId.PrintLnTerm -> SymbolId.Invalid,
      SymbolId.ReadIntTerm -> SymbolId.Invalid,
      SymbolId.ReadFloatTerm -> SymbolId.Invalid,
      SymbolId.ArrayTerm -> SymbolId.Invalid
    ),
    members = Map.empty,
    instructions = Seq.empty,
    position = InstructionPosition(0)
  )

  /**
   * Emit an instruction.
   *
   * @param instruction the instruction to emit
   */
  def emit(instruction: Instruction): Compilation[Unit] = update(ctx =>
    ctx.copy(
      instructions = ctx.instructions :+ instruction,
      position = ctx.position + 1
    )
  )

  /**
   * Emit several instructions.
   *
   * @param instructions the instructions to emit
   */
  def emitAll(instructions: Seq[Instruction]): Compilation[Unit] = update(ctx =>
    ctx.copy(
      instructions = ctx.instructions ++ instructions,
      position = ctx.position + instructions.size.assume
    )
  )

  /**
   * The position of the next instruction to emit.
   */
  def currentPosition: Compilation[InstructionPosition] = get.position

  /**
   * Add a compiled function.
   *
   * @param id the function's symbol
   * @param function the compiled form of the function
   */
  def addFunction(id: SymbolId, function: Function): Compilation[FunctionId] = modify: ctx =>
    val functionId =
      if id == SymbolId.Root then FunctionId.Root
      else ctx.functions.next

    (
      functionId,
      ctx.copy(
        functions = ctx.functions.withEntry(functionId, function),
        implementations = ctx.implementations.updated(id, functionId)
      )
    )

  /**
   * Add a compiled class.
   *
   * @param symbol the function's symbol
   * @param info the compiled form of the class
   */
  def addClass(symbol: SymbolId, info: ClassInfo): Compilation[Unit] = update(ctx =>
    ctx.copy(
      classes = ctx.classes.updated(symbol, info)
    )
  )

  def getClass(symbol: SymbolId): Compilation[ClassInfo] = get.classes(symbol)

  def getImplementation(symbol: SymbolId): Compilation[FunctionId] = get.implementations(symbol)

  /**
   * Check if the given definition is global.
   *
   * @param symbol the symbol of the definition to check
   * @return `true` if the definition is marked as global
   */
  def isGlobal(symbol: SymbolId): Compilation[Boolean] = get.globals.contains(symbol)

  /**
   * Mark a definition as global.
   *
   * @param symbol the symbol of the definition to declare as global
   * @param owner the module owning this symbol
   */
  def declareGlobal(symbol: SymbolId, owner: SymbolId): Compilation[Unit] = update(ctx =>
    ctx.copy(
      globals = ctx.globals.updated(symbol, owner)
    )
  )

  def getOwningClass(symbol: SymbolId): Compilation[Option[SymbolId]] = get.members.get(symbol)

  /**
   * Check if the given definition is a member.
   *
   * @param symbol the symbol of the definition to check
   * @return `true` if the definition is marked as member
   */
  def isMember(symbol: SymbolId): Compilation[Boolean] = get.members.contains(symbol)

  /**
   * Mark a definition as a member.
   *
   * @param symbol the symbol of the definition to declare as member
   */
  def declareMember(symbol: SymbolId, owner: SymbolId): Compilation[Unit] =
    update(ctx =>
      ctx.copy(
        members = ctx.members.updated(symbol, owner)
      )
    )

  /**
   * Emit an [[Instruction.Store]] or an [[Instruction.StoreGlobal]] depending on
   * whether the definition to store into is global or not.
   *
   * @param symbol the symbol of the definition to store into
   * @param position the source position of the instruction to emit
   */
  def emitStore(symbol: SymbolId, position: SourcePosition): Compilation[Unit] =
    if isGlobal(symbol) then emit(Instruction.StoreGlobal(symbol, position))
    else if isMember(symbol) then
      emit(Instruction.Load(SymbolId.ThisTerm, position))
      emit(Instruction.StoreSelect(symbol, position))
    else emit(Instruction.Store(symbol, position))

  /**
   * Emit an [[Instruction.Load]] or an [[Instruction.LoadGlobal]] depending on
   * whether the definition to load from is global or not.
   *
   * @param symbol the symbol of the definition to load from
   * @param position the source position of the instruction to emit
   */
  def emitLoad(symbol: SymbolId, position: SourcePosition): Compilation[Unit] =
    if isGlobal(symbol) then emit(Instruction.LoadGlobal(symbol, position))
    else if isMember(symbol) then
      emit(Instruction.Load(SymbolId.ThisTerm, position))
      emit(Instruction.LoadSelect(symbol, position))
    else emit(Instruction.Load(symbol, position))
