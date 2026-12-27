/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala.tools.nsc.transform.async

import scala.annotation.tailrec
import scala.collection.mutable
import scala.reflect.internal.Flags.{LIFTED, SYNTHETIC}
import scala.tools.nsc.transform.{Transform, TypingTransformers}
import scala.reflect.internal.util.{NoSourceFile, ReplBatchSourceFile, SourceFile}

abstract class AsyncPhase extends Transform with TypingTransformers with AnfTransform with Lifter with LiveVariables {
  self =>
  import global._

  private[async] var currentTransformState: AsyncTransformState = _
  private[async] val asyncNames = new AsyncNames[global.type](global)
  protected[async] val tracing = new Tracing

  val phaseName: String = "async"
  override def enabled: Boolean = settings.async.value

  private final case class AsyncAttachment(awaitSymbol: Symbol, postAnfTransform: Block => Block,
                                           stateDiagram: ((Symbol, Tree) => Option[String => Unit]),
                                           allowExceptionsToPropagate: Boolean) extends PlainAttachment

  // Optimization: avoid the transform altogether if there are no async blocks in a unit.
  private val sourceFilesToTransform = perRunCaches.newSet[SourceFile]()

  private def shouldTransform(unit: CompilationUnit): Boolean =
    // NoSourceFile can happen for, e.g., toolbox compilation; overestimate by always transforming them. See test/async/jvm/toolbox.scala
    unit.source == NoSourceFile || sourceFilesToTransform(unit.source) || (unit.source match {
      // scala/bug#13050, see also `PerRunReporting.repSrc`
      case r: ReplBatchSourceFile => sourceFilesToTransform(r.parserSource)
      case _ => false
    })

  private def asyncBodyOf(dd: DefDef): Tree = (dd.rhs: @unchecked) match {
    case Block(Apply(_, body :: Nil) :: Nil, Literal(Constant(()))) => body
  }

  private def newTransformState(dd: DefDef, attachment: AsyncAttachment, typingTransformer: TypingTransformer): AsyncTransformState = {
    // A method that is passed its state machine, rather than being a member of it, was local and has been lifted.
    // Lambdalift appended the locals that it refers to to its parameters, so drop those.
    val params = dd.vparamss.head.take(enteringPhase(currentRun.lambdaliftPhase)(dd.symbol.info.params.length)).map(_.symbol)
    val selfSym = if (dd.symbol.hasFlag(LIFTED)) params.head else NoSymbol
    val trSym = params.last
    new AsyncTransformState(
      attachment.awaitSymbol,
      attachment.postAnfTransform,
      attachment.stateDiagram,
      attachment.allowExceptionsToPropagate,
      typingTransformer,
      selfSym,
      trSym,
      asyncBodyOf(dd).tpe,
      asyncNames)
  }

  private def isDeferredAwait(tree: Tree): Boolean = tree.symbol != null && awaits.contains(tree.symbol)

  private var pendingErrors: mutable.ListBuffer[(Position, String)] = null

  def reportAsyncError(pos: Position, msg: String): Unit =
    if (pendingErrors == null) global.reporter.error(pos, msg) else pendingErrors += ((pos, msg))

  private def nakedAwaitMessage(sym: Symbol): String =
    sym.compileTimeOnlyMessage.getOrElse(s"`${sym.decodedName}` must be enclosed in an `async` block").stripPrefix(compileTimeOnlyPrefix)

  /** Reports the awaits that are left after the transform.
   *
   *  An await that is nested in its async block is unsupported. Any other is outside an async block that uses it, which
   *  is an error only if the await method is `@compileTimeOnly`: a macro or plugin can use a method that is also valid
   *  outside an async block.
   */
  private def reportRemainingAwaits(unit: CompilationUnit, asyncMethods: collection.Map[Symbol, Symbol]): Unit = {
    // The outermost definition that encloses `owner` and is nested in an async block that uses `await`, or NoSymbol.
    // Lambdalift has moved the definitions that were nested in the block, so follow the original owners.
    def nestedDefinition(owner: Symbol, await: Symbol): Symbol = {
      @tailrec def loop(sym: Symbol, outermost: Symbol): Symbol =
        if (sym == NoSymbol || sym.hasPackageFlag) NoSymbol
        else if (outermost != NoSymbol && asyncMethods.get(sym).contains(await)) outermost
        else {
          val outermost1 = if (sym.isMethod || sym.isClass || sym.isAnonymousFunction) sym else outermost
          if (outermost1 != NoSymbol && asyncBlockDefinitions.get(sym).contains(await)) outermost1
          else loop(sym.originalOwner, outermost1)
        }
      loop(owner, NoSymbol)
    }
    def kind(sym: Symbol): String =
      if (sym.isModuleClass) "nested object"
      else if (sym.isTrait) "nested trait"
      else if (sym.isAnonymousFunction) "nested function"
      else if (sym.isClass) "nested class"
      else if (sym.name.containsName(nme.LAZY_SLOW_SUFFIX)) "lazy val initializer"
      else if (sym.isArtifact && sym.name.startsWith(nme.LIFTED_TREE)) "try/catch"
      else "nested method"
    val asyncMethodAwaits = asyncMethods.valuesIterator.toSet
    object traverser extends Traverser {
      override def traverse(tree: Tree): Unit = {
        tree match {
          case rt: RefTree if isDeferredAwait(rt) || asyncMethodAwaits(rt.symbol) =>
            val nested = nestedDefinition(currentOwner, rt.symbol)
            if (nested != NoSymbol)
              reportAsyncError(rt.pos, s"${rt.symbol.decodedName} must not be used under a ${kind(nested)}.")
            else if (isDeferredAwait(rt))
              reportAsyncError(rt.pos, nakedAwaitMessage(rt.symbol))
          case _ =>
        }
        super.traverse(tree)
      }
    }
    traverser.traverse(unit.body)
  }

  // The await methods that are `@compileTimeOnly`
  private val awaits: mutable.Set[Symbol] = perRunCaches.newSet[Symbol]()

  // Definitions in an async block that were typed before the block became the body of the async method, mapped to the
  // await method of the block. Their original owner is the owner of the block, not the async method.
  private val asyncBlockDefinitions: mutable.Map[Symbol, Symbol] = perRunCaches.newMap[Symbol, Symbol]()

  /**
   * Mark the given method as requiring an async transform.
   * Refer to documentation in the public API that forwards to this method in src/reflect/scala/reflect/api/Internals.scala
   */
  final def markForAsyncTransform(owner: Symbol, method: DefDef, awaitMethod: Symbol,
                                  config: Map[String, AnyRef]): DefDef = {
    val pos = owner.pos
    if (!settings.async.value)
      reporter.warning(pos, s"${settings.async.name} must be enabled for async transformation.")
    sourceFilesToTransform += pos.source
    val postAnfTransform = config.getOrElse("postAnfTransform", (x: Block) => x).asInstanceOf[Block => Block]
    val stateDiagram = config.getOrElse("stateDiagram", (_: Symbol, _: Tree) => None).asInstanceOf[(Symbol, Tree) => Option[String => Unit]]
    val allowExceptionsToPropagate = config.contains("allowExceptionsToPropagate")
    method.updateAttachment(new AsyncAttachment(awaitMethod, postAnfTransform, stateDiagram, allowExceptionsToPropagate))
    method.updateAttachment(ForceMatchDesugar)
    method.rhs.foreach {
      case t @ (_: DefTree | _: Function) if t.hasExistingSymbol && t.symbol.owner == owner =>
        asyncBlockDefinitions(t.symbol) = awaitMethod
        if (t.symbol.isModule) asyncBlockDefinitions(t.symbol.moduleClass) = awaitMethod
      case _ =>
    }
    // Wrap in `{ expr: Any }` to force value class boxing before calling `completeSuccess`, see test/async/run/value-class.scala
    deriveDefDef(method) { rhs =>
      Block(Apply(gen.mkAttributedRef(definitions.Predef_locally), rhs :: Nil).updateAttachment(TypedExpectingUnitAttachment), Literal(Constant(())))
    }.updateAttachment(ChangeOwnerAttachment(owner))
  }

  def newTransformer(unit: CompilationUnit): AstTransformer = new AsyncTransformer(unit)

  private def compileTimeOnlyPrefix: String = "[async] "

  /** Should refchecks defer reporting `@compileTimeOnly` errors for `sym` and instead let this phase issue the warning
   *  if they survive the async tranform? */
  private[scala] def deferCompileTimeOnlyError(sym: Symbol): Boolean = settings.async.value && {
    awaits.contains(sym) || {
      val msg = sym.compileTimeOnlyMessage.getOrElse("")
      val shouldDefer =
        msg.startsWith(compileTimeOnlyPrefix) || (sym.name == nme.await) && msg.contains("must be enclosed") && sym.owner.info.member(nme.async) != NoSymbol
      if (shouldDefer) awaits += sym
      shouldDefer
    }
  }

  // TOOD: figure out how to make the root-level async built-in macro sufficiently configurable:
  //       replace the ExecutionContext implicit arg with an AsyncContext implicit that also specifies the type of the Future/Awaitable/Node/...?
  final class AsyncTransformer(unit: CompilationUnit) extends TypingTransformer(unit) {
    private lazy val liftableMap = new mutable.HashMap[Symbol, (Symbol, List[Tree])]()

    // The await method of each async method in this unit
    private val asyncMethods = mutable.HashMap[Symbol, Symbol]()

    override def transformUnit(unit: CompilationUnit): Unit = {
      if (settings.async.value) {
        pendingErrors = mutable.ListBuffer()
        try {
          if (shouldTransform(unit)) super.transformUnit(unit)
          if (asyncMethods.nonEmpty || awaits.exists(_.isInitialized)) reportRemainingAwaits(unit, asyncMethods)
          pendingErrors.sortBy(_._1.pointOrElse(0)).foreach { case (pos, msg) => global.reporter.error(pos, msg) }
        } finally pendingErrors = null
      }
    }

    // Together, these transforms below target this tree shaps
    // {
    //    class $STATE_MACHINE extends ... {
    //      def $APPLY_METHOD(....) = {
    //      ...
    //      }.updateAttachment(AsyncAttachment(...))
    //    }
    // }
    //
    // The RHS of the method is transformed into a state machine with that transformation tailored by the
    // `AsyncAttachment` (the await method, the post-ANF hook and so on). Local vals and vars that are referred to from multiple states
    // are lifted into fields of the enclosing class.
    override def transform(tree: Tree): Tree =
      super.transform(tree) match {
        case cd: ClassDef if liftableMap.contains(cd.symbol) =>
          val (applySym, liftedTrees) = liftableMap.remove(cd.symbol).get
          val liftedSyms = liftedTrees.iterator.map(_.symbol).toSet
          val cd1 = atOwner(cd.symbol) {
            deriveClassDef(cd)(impl => {
              deriveTemplate(impl)(liftedTrees ::: _)
            })
          }
          assert(localTyper.context.owner == cd.symbol.owner, "local typer context's owner must be ClassDef symbol's owner")
          val withFields = new UseFields(localTyper, cd.symbol, applySym, liftedSyms, NoSymbol).transform(cd1)
          withFields

        case dd: DefDef if dd.hasAttachment[AsyncAttachment] =>
          val asyncAttachment = dd.getAndRemoveAttachment[AsyncAttachment].get
          val asyncBody = asyncBodyOf(dd)

          atOwner(dd, dd.symbol) {
            val saved = currentTransformState
            currentTransformState = newTransformState(dd, asyncAttachment, this)
            val selfSym = currentTransformState.exteralFsmSelfParam
            asyncMethods(dd.symbol) = asyncAttachment.awaitSymbol
            try {
              val (newRhs, liftedTrees) = asyncTransform(asyncBody)
              liftableMap(currentTransformState.stateMachineClass) = (dd.symbol, liftedTrees)
              val liftedSyms = liftedTrees.iterator.map(_.symbol).toSet
              val withFields = new UseFields(localTyper, currentTransformState.stateMachineClass, dd.symbol, liftedSyms, selfSym).transform(newRhs)
              deriveDefDef(dd)(_ => withFields)
            } finally {
              currentTransformState = saved
            }
          }
        case transformed => transformed
      }

    private def asyncTransform(asyncBody: Tree): (Tree, List[Tree]) = {
      val transformState = currentTransformState
      import transformState.applySym

      val asyncPos = asyncBody.pos

      // We mark whether each sub-tree of `asyncBody` that do or do not contain an await in thus pre-processing pass.
      // The ANF transform can then efficiently query this to selectively transform the tree.
      markContainsAwait(asyncBody)

      // Transform to A-normal form:
      //  - no await calls in qualifiers or arguments,
      //  - if/match only used in statement position.
      val anfTree: Block = transformState.postAnfTransform(new AnfTransformer(localTyper).apply(asyncBody))

      // The ANF transform re-parents some trees, so the previous traversal to mark ancestors of
      // await is no longer reliable. Clear previous results and run it again for use in the `buildAsyncBlock`.
      cleanupContainsAwaitAttachments(anfTree)
      markContainsAwait(anfTree)

      val asyncBlock = buildAsyncBlock(anfTree)

      val liftedFields: List[Tree] = liftables(asyncBlock.asyncStates)

      // Null out lifted fields become unreachable at each state.
      val nullOut = true
      if (nullOut) {
        for ((state, (preNulls, postNulls)) <- fieldsToNullOut(asyncBlock.asyncStates, asyncBlock.asyncStates.last, liftedFields)) {
          val asyncState = asyncBlock.asyncStates.find(_.state == state).get
          if (asyncState.hasNonTerminalNextState)
            asyncState.insertNullAssignments(preNulls.iterator, postNulls.iterator)
        }
      }

      // Assemble the body of the apply method, which is dispactches on the current state id.
      val applyBody = atPos(asyncPos)(asyncBlock.onCompleteHandler)

      // Logging
      if ((settings.isDebug && shouldLogAtThisPhase))
        logDiagnostics(anfTree, asyncBlock, asyncBlock.asyncStates.map(_.toString))
      // Offer async frontends a change to produce the .dot diagram
      transformState.dotDiagram(applySym, asyncBody).foreach(f => f(asyncBlock.toDot))

      cleanupContainsAwaitAttachments(applyBody)

      (applyBody, liftedFields)
    }

    // Adjust the tree to:
    //   - lifted local variables are entered into the scope of the state machine class
    //   - references to them are rewritten as referencs to the fields.
    //   - the rhs of ValDefs that initialize such fields is turned into an assignment to the field
    //   - a function reads the fields it refers to when it is created
    private class UseFields(initLocalTyper: analyzer.Typer, stateMachineClass: Symbol,
                            applySym: Symbol, liftedSyms: Set[Symbol], selfSym: Symbol) extends TypingTransformer(initLocalTyper) {
      private def fieldSel(tree: Tree) = {
        // Only the async method refers to lifted locals: lambdalift has passed them to everything nested in it
        assert(currentClass == stateMachineClass || selfSym != NoSymbol, s"reference to ${tree.symbol} from $currentClass")
        val thisRef = if (selfSym != NoSymbol) gen.mkAttributedIdent(selfSym) else gen.mkAttributedThis(stateMachineClass)
        atPos(tree.pos)(Select(thisRef.setType(stateMachineClass.tpe), tree.symbol).setType(tree.symbol.tpe))
      }
      override def transform(tree: Tree): Tree = tree match {
        case ValDef(_, _, _, rhs) if liftedSyms(tree.symbol) && currentOwner == applySym =>
          // Drop the lifted definitions from the apply method
          val rhs1 = transform(rhs.changeOwner(tree.symbol, currentOwner))
          deriveTree(rhs1, definitions.UnitTpe)(t => treeCopy.Assign(rhs1, fieldSel(tree), adapt(t, tree.symbol.tpe)))
        case md: MemberDef =>
          if (currentOwner == stateMachineClass) {
            if (liftedSyms(tree.symbol)) {
              stateMachineClass.info.decls.enter(md.symbol)
              super.transform(tree)
            } else if (md.symbol == applySym || md.symbol == stateMachineClass) {
              super.transform(tree)
            } else tree
          } else super.transform(tree)
        case Assign(i @ Ident(name), rhs) if liftedSyms(i.symbol) =>
          treeCopy.Assign(tree, fieldSel(i), adapt(transform(rhs), i.symbol.tpe))
        case Ident(name) if liftedSyms(tree.symbol) =>
          fieldSel(tree).setType(tree.tpe)
        case fn: Function =>
          // lambdalift has made the function body a call to a method, passing the locals that the function refers to,
          // which delambdafy captures when it creates the function. A local in the body of a loop is a new variable in
          // each iteration, but all iterations share the field that it is lifted to, so read the field when the
          // function is created rather than when it is called. A var that a function refers to is a box by now, so
          // the function still shares the variable with the rest of its iteration.
          val captured = fn.body.collect { case i: Ident if liftedSyms(i.symbol) => i.symbol }.distinct
          if (captured.isEmpty) super.transform(tree)
          else {
            val copies = captured.map { sym =>
              val copy = currentOwner.newTermSymbol(unit.freshTermName(sym.name.toStringWithSuffix("$")), tree.pos, SYNTHETIC).setInfo(sym.info)
              atPos(tree.pos)(ValDef(copy, fieldSel(Ident(sym).setPos(tree.pos))).setType(NoType))
            }
            val fn1 = super.transform(tree.substituteSymbols(captured, copies.map(_.symbol)))
            atPos(tree.pos)(Block(copies, fn1).setType(fn1.tpe))
          }
        case _: TypeTree =>
          tree
        case _ =>
          super.transform(tree)
      }

      // Use localTyper to adapt () to BoxedUnit in `val ifRes: Object; if (cond) "" else ()`
      private def adapt(tree: Tree, pt: Type): Tree = localTyper.typed(tree, pt)
    }

    private def logDiagnostics(anfTree: Tree, block: AsyncBlock, states: Seq[String]): Unit = {
      val pos = currentTransformState.applySym.pos
      val location = try pos.source.path catch { case _: UnsupportedOperationException => pos.toString }
      inform(s"In file '$location':")
      inform(s"ANF transform expands to:\n $anfTree")
      states foreach (s => inform(s))
      inform("===== DOT =====")
      inform(block.toDot)
    }
  }
}
