package org.algorab.resolution

import io.github.iltotore.iron.autoRefine
import org.algorab.AlgorabProgram
import org.algorab.ast.Identifier
import org.algorab.ast.ScopeId
import org.algorab.ast.Symbol
import org.algorab.ast.Symbol.Namespace
import org.algorab.ast.Symbol.Root.position
import org.algorab.ast.SymbolId
import org.algorab.ast.raw
import org.algorab.ast.raw.Import.Selector
import org.algorab.ast.raw.Param
import org.algorab.ast.resolved
import org.algorab.util.SourcePosition
import purelogic.*
import scala.annotation.tailrec
import org.algorab.resolution.ResolutionError.AssignNotVariable
import org.algorab.ast.Modifier

/**
 * The name resolution phase.
 */
object Resolver:

  /**
   * Declare a package if needed and resolve it.
   *
   * @param ownerId the root owner of the packages to create
   * @param scopes the current scope path
   * @param path the remaining package path to declare/resolve
   * @return the id of the package and its scope path, typically for `package a.b.c` it will be `List(scopeA, scopeB, scopeC)`
   */
  @tailrec
  def declarePackage(ownerId: SymbolId, scopes: List[ScopeId], path: List[(Identifier, SourcePosition)]): Resolution[(SymbolId, List[ScopeId])] =
    path match
      case Nil => (ownerId, scopes)
      case (head, headPosition) :: tail =>
        val headScope = get.scopes(scopes.head)
        headScope.localTerms.get(head) match
          case Some((id, _)) => get.symbols(id) match
              case namespace: Symbol.Namespace => declarePackage(id, namespace.memberScope :: scopes, tail)
              case other =>
                write(ResolutionError.NotANamespace(other, headPosition))
                (SymbolId.Invalid, List(ScopeId.Invalid))
          case None =>
            val packageId = get.symbols.next
            val scopeId = get.scopes.next
            val packageSymbol = ResolutionContext.declareSymbol(Symbol.Package(
              packageId,
              head,
              Some(ownerId),
              scopeId
            ))

            update(context =>
              context.copy(
                scopes = context.scopes
                  .withValue(ResolutionScope.empty(Some(packageId)))
                  .withEntry(scopes.head, headScope.withLocalTerm(head, packageId, true))
              )
            )

            declarePackage(packageId, scopeId :: scopes, tail)

  def declareProgramPackage(program: raw.Program): Resolution[(SymbolId, List[ScopeId])] =
    declarePackage(SymbolId.Root, List(ScopeId.Root), program.packageName)

  /**
   * Declare all qualified members of a parsed file.
   *
   * @param program the parsed file to visit
   * @return the package id and scope path of the root of this source file
   */
  def declareProgram(program: raw.Program, owner: SymbolId, packageScope: List[ScopeId]): Resolution[Unit] =
    ResolutionContext.inScopePath(packageScope)(
      declareAllStatements(program.statements, owner == SymbolId.Root)
    )

  /**
   * Resolve the given parsed file.
   *
   * @param program the parsed file to resolve
   * @param owner the owner of this parsed file aka its package, possibly [[SymbolId.Root]] for package-less files
   * @param packageScope the scope path of the root of this source file
   * @return a representation of the same file with all its names resolved
   */
  def resolveProgram(program: raw.Program, owner: SymbolId, packageScope: List[ScopeId]): Resolution[resolved.Program] =
    if owner == SymbolId.Root then
      resolved.Program.Script(
        statements = ResolutionContext.inScopePath(packageScope)(program.statements.flatMap(resolveStatement))
      )
    else
      resolved.Program.Module(
        owner = owner,
        definitions = ResolutionContext.inScopePath(packageScope)(
          program
            .statements
            .flatMap:
              case definition: raw.Definition => resolveDefinition(definition)
              case importClause: raw.Import =>
                resolveImport(importClause)
                None
              case _: raw.Expr.Invalid => None
              case expr: raw.Expr =>
                write(ResolutionError.TopLevelStatementInModule(expr.position))
                None
        )
      )

  /**
   * Resolve the given type.
   *
   * @param tpe the type to resolve
   * @param position the position where the resolution occurs, used for reporting purpose
   * @return a representation of the same type with all its names resolved
   */
  def resolveType(tpe: raw.Type, position: SourcePosition): Resolution[resolved.Type] = tpe match
    case raw.Type.Ref(name)        => resolved.Type.Ref(ResolutionContext.getLocalType(name, position))
    case raw.Type.Apply(tpe, args) => resolved.Type.Apply(resolveType(tpe, position), args.map(resolveType(_, position)))
    case raw.Type.Inferred         => resolved.Type.Inferred

  def resolveArgument(argument: raw.Argument): Resolution[resolved.Argument] = argument match
    case raw.Argument.Positional(expr, variadic) => resolved.Argument.Positional(resolveExpr(expr), variadic)

  /**
   * Declare all given statements.
   *
   * @param statements the statements to declare
   * @param isBlock whether these statements reside in a [[raw.Expr.Block]] or not
   */
  def declareAllStatements(statements: List[raw.Statement], isBlock: Boolean): Resolution[Unit] =
    statements.foreach:
      case definition: raw.Definition => declareDefinition(definition, isBlock)
      case _                          =>

  /**
   * Resolve the given statement.
   *
   * @param statement the statement to resolve
   * @return a representation of the same statement with all its names resolved
   */
  def resolveStatement(statement: raw.Statement): Resolution[List[resolved.Statement]] = statement match
    case importClause: raw.Import =>
      resolveImport(importClause)
      Nil
    case definition: raw.Definition => resolveDefinition(definition)
    case expr: raw.Expr             => List(resolveExpr(expr))

  /**
   * Resolve the given import clause.
   *
   * @param importClause the import clause to resolve
   */
  def resolveImport(importClause: raw.Import): Resolution[Unit] =
    val (head, headPosition) :: tail = importClause.path.runtimeChecked
    val (qualifier, qualifierPosition) = tail.foldLeft((ResolutionContext.getLocalTerm(head, headPosition), headPosition)):
      case ((symbol, symbolPosition), (segment, segmentPosition)) =>
        if symbol == SymbolId.Invalid then (symbol, symbolPosition)
        else (ResolutionContext.getMemberTermOrFail(symbol, segment, symbolPosition, segmentPosition), segmentPosition)

    resolveSelector(qualifier, importClause.selector, qualifierPosition)

  def resolveParams(typeParams: List[Identifier], params: List[raw.Param]): Resolution[(List[SymbolId], List[resolved.Param])] =
    val resolvedTypeParams = typeParams.map(name => ResolutionContext.declareType(Symbol.TypeAlias(_, name, None, position)))

    val resolvedParams =
      params.map:
        case raw.Param.Simple(name, tpe, default, paramPosition) => resolved.Param.Simple(
            symbol = ResolutionContext.declareTerm(Symbol.Variable(_, name, None, false, paramPosition), initialized = false),
            tpe = resolveType(tpe, paramPosition),
            default = default.map(resolveExpr),
            position = paramPosition
          )

        case raw.Param.Varargs(name, tpe, paramPosition) => resolved.Param.Varargs(
            symbol = ResolutionContext.declareTerm(Symbol.Variable(_, name, None, false, paramPosition), initialized = false),
            tpe = resolveType(tpe, paramPosition),
            position = paramPosition
          )

    params.foreach(param => ResolutionContext.initializeLocalTerm(param.name))

    (resolvedTypeParams, resolvedParams)

  def checkModifiers(symbol: SymbolId, allowed: Set[Modifier], modifiers: List[Modifier]): Resolution[Unit] =
    val blacklisted = modifiers.filterNot(allowed.contains)
    if !blacklisted.isEmpty then write(ResolutionError.InvalidModifiers(get.symbols(symbol), blacklisted, position))

  /**
   * Declare the given definition.
   *
   * @param definition the definition to declare
   * @param isBlock whether this definition resides in a [[raw.Expr.Block]] or not
   */
  def declareDefinition(definition: raw.Definition, isBlock: Boolean): Resolution[Unit] = definition match
    case raw.Definition.Val(modifiers, name, _, expr, position) =>
      val symbol = ResolutionContext.declareTerm(Symbol.Variable(_, name, None, modifiers.contains(Modifier.Mutable), position), initialized = !isBlock)
      checkModifiers(symbol, Set(Modifier.Mutable), modifiers)
    case raw.Definition.Function(modifiers, name, _, _, _, body, position) =>
      if ResolutionContext.currentScope.owner.isEmpty then write(ResolutionError.NestedFunctionNotImplemented(position))
      val symbol = ResolutionContext.declareTerm(Symbol.Function(_, name, None, modifiers.contains(Modifier.Open), modifiers.contains(Modifier.Override), position))
      checkModifiers(symbol, Set(Modifier.Open, Modifier.Override), modifiers)
    case raw.Definition.Class(modifiers, name, _, _, _, body, position) =>
      if ResolutionContext.currentScope.owner.isEmpty then write(ResolutionError.NestedFunctionNotImplemented(position))

      val (objectId, objectSymbol) = ResolutionContext.currentScope.localTerms.get(name).map((id, _) => (id, get.symbols(id))) match
        case Some(id, symbol: Symbol.Object) if symbol.companionClass == None => (id, symbol)
        case _ =>
          val id = get.symbols.next
          val objectScope = get.scopes.next
          update(ctx => ctx.copy(scopes = ctx.scopes.withEntry(objectScope, ResolutionScope.empty(Some(id)))))
          (
            ResolutionContext.declareTerm(Symbol.Object(_, name, None, objectScope, None, position)),
            get.symbols(id).asInstanceOf[Symbol.Object]
          )

      val classId = get.symbols.next
      val classScope = get.scopes.next
      val classConstructor = get.symbols.next + 1
      ResolutionContext.declareType(Symbol.Class(_, name, None, classScope, classConstructor, SymbolId.AnyType, objectId, modifiers.contains(Modifier.Open), position)).asInstanceOf[Unit]
      ResolutionContext.declareSymbol(Symbol.Function(classConstructor, Identifier("apply"), None, false, false, position)).asInstanceOf[Unit]
      checkModifiers(classId, Set(Modifier.Open), modifiers)
      update(ctx =>
        ctx.copy(
          scopes = ctx.scopes
            .withEntry(objectSymbol.memberScope, ctx.scopes(objectSymbol.memberScope).withLocalTerm(Identifier("apply"), classConstructor, true))
            .withEntry(classScope, ResolutionScope.empty(Some(classId))),
          symbols = ctx.symbols.withEntry(objectId, ctx.symbols(objectId).asInstanceOf[Symbol.Object].copy(companionClass = Some(classId)))
        )
      )

  /**
   * Resolve the given definition.
   *
   * @param statement the definition to resolve
   * @return a representation of the same definition with all its names resolved
   */
  def resolveDefinition(definition: raw.Definition): Resolution[List[resolved.Definition]] = definition match
    case raw.Definition.Val(modifiers, name, tpe, expr, position) =>
      val mutable = modifiers.contains(Modifier.Mutable)
      ResolutionContext.initializeLocalTerm(name)
      List(
        ResolutionContext.assignDeclaration(ResolutionContext.getLocalTerm(name, position))(
          resolved.Definition.Val(
            ResolutionContext.getLocalTerm(name, position),
            resolveType(tpe, position),
            resolveExpr(expr),
            mutable,
            position
          )
        )
      )
    case raw.Definition.Function(_, name, typeParams, params, retType, body, position) =>
      val id = ResolutionContext.getLocalTerm(name, position)
      ResolutionContext.inNewScope(Some(id))(
        List(
          ResolutionContext.assignDeclaration(id):
            val (resolvedTypeParams, resolvedParams) = resolveParams(typeParams, params)

            resolved.Definition.Function(
              id,
              resolvedTypeParams,
              resolvedParams,
              resolveType(retType, position),
              resolveExpr(body),
              position
            )
        )
      )
    
    case raw.Definition.Class(_, name, typeParams, params, parents, definitions, position) =>
      val id = ResolutionContext.getLocalType(name, position)
      val symbol = get.symbols(id).asInstanceOf[Symbol.Class]
      ResolutionContext.inScope(symbol.memberScope):
        val (resolvedTypeParams, resolvedParams) = resolveParams(typeParams, params)

        val (classParent: resolved.Parent.Class, traitParents) = (
          parents match
            case Nil => (resolved.Parent.Class(SymbolId.AnyType, Nil, Nil, position), Nil)
            case raw.Parent(name, typeArgs, args, parentPosition) :: Nil =>
              val parentSymbolId = ResolutionContext.getLocalType(name, parentPosition)
              val parentSymbol = get.symbols(parentSymbolId)
              update(ctx => ctx.copy(symbols = ctx.symbols.withEntry(id, symbol.copy(classParent = parentSymbolId))))
              (
                parentSymbol match
                  case parentClassSymbol: Symbol.Class =>
                    if !parentClassSymbol.open then write(ResolutionError.MissingOpenClass(symbol, parentClassSymbol, parentPosition))
                    resolved.Parent.Class(
                      symbol = ResolutionContext.getLocalType(name, parentPosition),
                      typeArgs = typeArgs.map(resolveType(_, parentPosition)),
                      args = args.map(resolveArgument),
                      position = parentPosition
                    )
                  case _ =>
                    if parentSymbolId != SymbolId.Invalid then write(ResolutionError.InvalidClassParent(parentSymbol, parentPosition))
                    resolved.Parent.Class(SymbolId.AnyType, Nil, Nil, parentPosition)
                ,
                Nil
              )
            case _ => ???
        ).runtimeChecked //Scala bug : RHS is widened to (resolved.Parent, List[resolved.Parent])

        val constructorOutput =
          if resolvedTypeParams.isEmpty then resolved.Type.Ref(id)
          else resolved.Type.Apply(resolved.Type.Ref(id), resolvedTypeParams.map(resolved.Type.Ref.apply))

        val constructor = ResolutionContext.assignDeclaration(symbol.constructor)(
          resolved.Definition.Function(
            symbol.constructor,
            resolvedTypeParams,
            resolvedParams,
            constructorOutput,
            resolved.Expr.Instantiate(
              id,
              resolvedTypeParams.map(resolved.Type.Ref.apply),
              resolvedParams.map(param => resolved.Expr.VarCall(param.symbol, param.position)),
              position
            ),
            position
          )
        )

        val companion =
          if !get.declarations.contains(symbol.companionObject) then
            Some(
              ResolutionContext.assignDeclaration(symbol.companionObject)(
                resolved.Definition.Object(
                  symbol.companionObject,
                  List(constructor),
                  position
                )
              )
            )
          else None

        declareAllStatements(definitions, false)

        List(
          ResolutionContext.assignDeclaration(id)(
            resolved.Definition.Class(
              id,
              resolvedTypeParams,
              resolvedParams,
              classParent,
              definitions.flatMap(resolveDefinition),
              position
            )
          )
        ) ++ companion

  /**
   * Resolve the given expression.
   *
   * @param expr the expression to resolve
   * @return a representation of the same expression with all its names resolved
   */
  def resolveExpr(expr: raw.Expr): Resolution[resolved.Expr] = expr match
    case raw.Expr.LBool(value, position)              => resolved.Expr.LBool(value, position)
    case raw.Expr.LInt(value, position)               => resolved.Expr.LInt(value, position)
    case raw.Expr.LFloat(value, position)             => resolved.Expr.LFloat(value, position)
    case raw.Expr.LChar(value, position)              => resolved.Expr.LChar(value, position)
    case raw.Expr.LString(value, position)            => resolved.Expr.LString(value, position)
    case raw.Expr.Not(expr, position)                 => resolved.Expr.Not(resolveExpr(expr), position)
    case raw.Expr.Equal(left, right, position)        => resolved.Expr.Equal(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.NotEqual(left, right, position)     => resolved.Expr.NotEqual(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Less(left, right, position)         => resolved.Expr.Less(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.LessEqual(left, right, position)    => resolved.Expr.LessEqual(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Greater(left, right, position)      => resolved.Expr.Greater(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.GreaterEqual(left, right, position) => resolved.Expr.GreaterEqual(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Plus(expr, position)                => resolved.Expr.Plus(resolveExpr(expr), position)
    case raw.Expr.Minus(expr, position)               => resolved.Expr.Minus(resolveExpr(expr), position)
    case raw.Expr.Add(left, right, position)          => resolved.Expr.Add(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Sub(left, right, position)          => resolved.Expr.Sub(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Mul(left, right, position)          => resolved.Expr.Mul(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Div(left, right, position)          => resolved.Expr.Div(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.IntDiv(left, right, position)       => resolved.Expr.IntDiv(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Mod(left, right, position)          => resolved.Expr.Mod(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.And(left, right, position)          => resolved.Expr.And(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.Or(left, right, position)           => resolved.Expr.Or(resolveExpr(left), resolveExpr(right), position)
    case raw.Expr.VarCall(name, position) =>
      val id = ResolutionContext.getLocalTerm(name, position)
      ResolutionContext.getOwningClass(id) match
        case Some(clazz) => write(ResolutionError.MemberReferenceWithoutThis(name, clazz.name, position))
        case _           =>

      resolved.Expr.VarCall(id, position)
    case raw.Expr.Assign(name, expr, position) =>
      val id = ResolutionContext.getLocalTerm(name, position)
      ResolutionContext.getOwningClass(id) match
        case Some(clazz) => write(ResolutionError.MemberReferenceWithoutThis(name, clazz.name, position))
        case _           =>

      //vérification de mut

      get.symbols(id) match
        case variable: Symbol.Variable =>
          if !variable.mutable then write(ResolutionError.NotMutable(variable, position))
          resolved.Expr.Assign(id, resolveExpr(expr), position)
        case symbol =>
          write(ResolutionError.AssignNotVariable(symbol, position))
          resolved.Expr.Invalid(position)
      
    case raw.Expr.Select(expr, member, position) =>
      resolveExpr(expr) match
        case resolvedExpr @ resolved.Expr.VarCall(symbol, symbolPosition) =>
          if get.symbols(symbol).isInstanceOf[Symbol.Namespace] then
            ResolutionContext.getMemberTerm(symbol, member, symbolPosition) match
              case None => resolved.Expr.Select(resolvedExpr, member, position)
              case Some(memberSymbol) =>
                resolved.Expr.VarCall(
                  memberSymbol,
                  position
                )
          else
            resolved.Expr.Select(resolvedExpr, member, position)

        case resolvedExpr => resolved.Expr.Select(resolvedExpr, member, position)

    case raw.Expr.AssignField(expr, member, right, position) => resolved.Expr.AssignField(resolveExpr(expr), member, resolveExpr(right), position)

    case raw.Expr.This(position) =>
      val classOpt = get
        .scopePath
        .map(get.scopes.apply)
        .flatMap(_.owner.filter(get.symbols(_).isInstanceOf[Symbol.Class]))
        .headOption

      classOpt match
        case Some(id) => resolved.Expr.This(id, position)
        case None =>
          write(ResolutionError.InvalidThis(position))
          resolved.Expr.Invalid(position)

    case raw.Expr.Apply(expr, args, position) => resolved.Expr.Apply(resolveExpr(expr), args.map(resolveArgument), position)
    case raw.Expr.TypeApply(expr, args, position) => resolved.Expr.TypeApply(
        resolveExpr(expr),
        args.map(resolveType(_, position)),
        position
      )
    case raw.Expr.Block(statements, position) => ResolutionContext.inNewScope(None):
        declareAllStatements(statements, true)
        resolved.Expr.Block(statements.flatMap(resolveStatement), position)
    case raw.Expr.If(cond, ifTrue, ifFalse, position) => resolved.Expr.If(resolveExpr(cond), resolveExpr(ifTrue), resolveExpr(ifFalse), position)
    case raw.Expr.While(cond, body, position)         => resolved.Expr.While(resolveExpr(cond), resolveExpr(body), position)
    case raw.Expr.For(iterator, iterable, body, position) =>
      ResolutionContext.inNewScope(None)(
        resolved.Expr.For(
          ResolutionContext.declareTerm(Symbol.Variable(_, iterator, None, false, position)),
          resolveExpr(iterable),
          resolveExpr(body),
          position
        )
      )
    case raw.Expr.Invalid(position) => resolved.Expr.Invalid(position)

  /**
   * Resolve the given selector.
   *
   * @param qualifier the symbol owning the members to import
   * @param selector the member selector
   * @param qualifierPosition the source position of the owning symbol, used for error production
   */
  def resolveSelector(qualifier: SymbolId, selector: Selector, qualifierPosition: SourcePosition): Resolution[Unit] = selector match
    case Selector.Simple(name, position) =>
      ResolutionContext.importMember(qualifier, name, name, qualifierPosition, position)

    case Selector.Wildcard(position) =>
      get.symbols(qualifier) match
        case namespace: Namespace =>
          val namespaceScope = get.scopes(namespace.memberScope)
          ResolutionContext.updateCurrentScope(scope =>
            scope.copy(
              localTerms = scope.localTerms ++ namespaceScope.localTerms,
              localTypes = scope.localTypes ++ namespaceScope.localTypes
            )
          )
        case sym =>
          write(ResolutionError.NotANamespace(sym, qualifierPosition))

    case Selector.Rename(name, alias, position) =>
      ResolutionContext.importMember(qualifier, name, alias, qualifierPosition, position)

  /**
   * Resolve the names of the given programs.
   *
   * @param programs the parsed programs to resolve
   * @return the resolved programs and the resolution context, containing information about the declared modules and symbols
   */
  def apply(programs: Seq[raw.Program]): AlgorabProgram[(ResolutionContext, Seq[resolved.Program])] =
    Resolution:
      val declaredPackages = programs.map(program => (program, Resolver.declareProgramPackage(program)))
      if declaredPackages.count(_._2._1 == SymbolId.Root) > 1 then
        write(ResolutionError.MultipleScriptFiles(SourcePosition.BuiltIn))
        fail(())
      else
        declaredPackages
          .tapEach:
            case (program, (packageId, packageScope)) => Resolver.declareProgram(program, packageId, packageScope)
          .map:
            case (program, (packageId, packageScope)) => Resolver.resolveProgram(program, packageId, packageScope)
