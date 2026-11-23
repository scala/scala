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

package scala.tools.nsc
package transform

import scala.collection.mutable


/** A base class for transforms.
 *  A transform contains a compiler phase which applies a tree transformer.
 */
trait TypingTransformers extends TypeAssigners {

  val global: Global
  import global._

  protected def newRootLocalTyper(unit: CompilationUnit): analyzer.Typer = if (phase.erasedTypes)
    erasure.erasureAnalyzer.newTyper(erasure.erasureAnalyzer.rootContextPostTyper(unit, EmptyTree)).asInstanceOf[analyzer.Typer]
  else // TODO: AM: should some phases use a regular rootContext instead of a post-typer one??
    analyzer.newTyper(analyzer.rootContextPostTyper(unit, EmptyTree))

  /** A transformer whose typer's context follows the owners it enters, made only when `localTyper` is read: most
   *  definitions are transformed without typing anything.
   */
  abstract class TypingTransformer(initLocalTyper: global.analyzer.Typer) extends TypeAssigner {
    /** A transformer whose root typer for `unit` is made when it is first needed. */
    def this(unit: CompilationUnit) = {
      this(null: analyzer.Typer)
      rootUnit = unit
      if (unit.hasXml) localTyper // a missing scala.xml is reported when the root context is made
    }

    private[this] var _localTyper: analyzer.Typer = initLocalTyper
    // Without an initial typer, the unit to make the root typer for.
    private[this] var rootUnit: CompilationUnit = _
    // Frames below `materialized` have a context; `parentContexts(i)` is restored when frame `i` exits.
    private[this] var parentContexts = new Array[analyzer.Context](16)
    private[this] var materialized   = 0

    /** The typer, its context made for the innermost owner entered. */
    def localTyper: analyzer.Typer = {
      if (materialized < frames || (_localTyper eq null)) materialize()
      _localTyper
    }
    def localTyper_=(typer: analyzer.Typer): Unit = {
      if (materialized < frames) materialize()
      _localTyper = typer
    }

    /** The owner of `localTyper`'s context, without making it. */
    override protected def enclosingOwner: Symbol =
      if (materialized < frames) frameOwners(frames - 1)
      else if (_localTyper eq null) rootMirror.RootClass
      else _localTyper.context.owner
    override protected def fallbackTyper(why: String): analyzer.Typer = localTyper

    /** The typer to start from, made when first needed if the transformer was given none. */
    protected def initialTyper(): analyzer.Typer = newRootLocalTyper(rootUnit)

    private def materialize(): Unit = {
      if (_localTyper eq null) _localTyper = initialTyper()
      while (materialized < frames) {
        val i = materialized
        val context = _localTyper.context
        parentContexts(i) = context
        _localTyper.context = context.make(frameTrees(i), frameOwners(i))
        materialized = i + 1
      }
    }

    /** The context of the innermost frame entered with `owner`, made now if needed, or `NoContext`. */
    protected def enclosingContext(owner: Symbol): analyzer.Context = {
      var i = frames - 1
      while (i >= 0 && (frameOwners(i) ne owner)) i -= 1
      if (i < 0) analyzer.NoContext
      else {
        materialize()
        if (i + 1 < frames) parentContexts(i + 1) else _localTyper.context
      }
    }

    currentOwner = if (_localTyper eq null) rootMirror.RootClass else _localTyper.context.owner

    override protected def enterOwner(tree: Tree, owner: Symbol): Int = {
      val i = super.enterOwner(tree, owner)
      if (i == parentContexts.length) parentContexts = java.util.Arrays.copyOf(parentContexts, i * 2)
      i
    }

    /** Pops frame `i`, restoring the owner and, if it was made, the context from before it. */
    override protected def exitOwner(i: Int): Unit = {
      super.exitOwner(i)
      if (materialized > i) {
        _localTyper.context = parentContexts(i)
        parentContexts(i) = null
        materialized = i
      }
    }
  }

  /** A transformer that tracks the trees and owners it has entered, with no typing context. */
  abstract class OwnerStackTransformer extends AstTransformer {
    // The frames entered by `atOwner`, and the owner before frame `i` was entered, restored when it exits.
    protected[this] var frameTrees  = new Array[Tree](16)
    protected[this] var frameOwners = new Array[Symbol](16)
    private[this] var prevOwners    = new Array[Symbol](16)
    protected[this] var frames      = 0

    protected var curTree: Tree = _

    @inline override final def atOwner[A](owner: Symbol)(trans: => A): A = atOwner(curTree, owner)(trans)

    /** `trans` with `owner` entered; `@inline final` so that call sites allocate no closure for `trans`. */
    @inline final def atOwner[A](tree: Tree, owner: Symbol)(trans: => A): A = {
      val i = enterOwner(tree, owner)
      try trans finally exitOwner(i)
    }

    /** Enters `owner`; returns the frame index for `exitOwner`. Override both to keep more state per owner. */
    protected def enterOwner(tree: Tree, owner: Symbol): Int = {
      val i = frames
      if (i == frameTrees.length) {
        frameTrees = java.util.Arrays.copyOf(frameTrees, i * 2)
        frameOwners = java.util.Arrays.copyOf(frameOwners, i * 2)
        prevOwners = java.util.Arrays.copyOf(prevOwners, i * 2)
      }
      frameTrees(i) = tree
      frameOwners(i) = if (owner.isModuleNotMethod) owner.moduleClass else owner
      prevOwners(i) = currentOwner
      frames = i + 1
      currentOwner = owner
      i
    }

    /** Pops frame `i`, restoring the owner from before it. */
    protected def exitOwner(i: Int): Unit = {
      currentOwner = prevOwners(i)
      frameTrees(i) = null
      frameOwners(i) = null
      prevOwners(i) = null
      frames = i
    }

    override def transform(tree: Tree): Tree = {
      curTree = tree
      tree match {
        case Template(_, _, _) =>
          // enter template into context chain
          atOwner(currentOwner) { tree.transform(this) }
        case PackageDef(_, _) =>
          atOwner(tree.symbol) { tree.transform(this) }
        case _: ValDef | _: DefDef | _: ClassDef | _: ModuleDef | _: TypeDef | _: Function =>
          transformDefinition(tree)
        case _ =>
          tree.transform(this)
      }
    }

    /** `tree.transform(this)` for a definition, entering its owner without `Transformer.atOwner`'s closure.
     *  Keep in step with `Trees.itransform`.
     */
    private def transformDefinition(tree: Tree): Tree = {
      val owner = tree match {
        case _: ModuleDef => tree.symbol.map(_.asModule.moduleClass)
        case _            => tree.symbol
      }
      val i = enterOwner(tree, owner)
      try tree match {
        case vd @ ValDef(mods, name, tpt, rhs) =>
          treeCopy.ValDef(vd, transformModifiers(mods), name, transform(tpt), transform(rhs))
        case dd @ DefDef(mods, name, tparams, vparamss, tpt, rhs) =>
          treeCopy.DefDef(dd, transformModifiers(mods), name, transformTypeDefs(tparams), transformValDefss(vparamss),
            transform(tpt), transform(rhs))
        case cd @ ClassDef(mods, name, tparams, impl) =>
          treeCopy.ClassDef(cd, transformModifiers(mods), name, transformTypeDefs(tparams), transformTemplate(impl))
        case md @ ModuleDef(mods, name, impl) =>
          treeCopy.ModuleDef(md, transformModifiers(mods), name, transformTemplate(impl))
        case td @ TypeDef(mods, name, tparams, rhs) =>
          treeCopy.TypeDef(td, transformModifiers(mods), name, transformTypeDefs(tparams), transform(rhs))
        case fun @ Function(vparams, body) =>
          treeCopy.Function(fun, transformValDefs(vparams), transform(body))
        case _ => throw new MatchError(tree)
      } finally exitOwner(i)
    }
    def transformAtOwner(owner: Symbol, tree: Tree): Tree = atOwner(tree, owner) { transform(tree) }
  }

  private object ThicketAttachment
  /** A base class for typing transformers that need to perform "thicket expansion". A thicket is the output of a
   *  transformation that is flattened into the enclosing block.
   */
  abstract class ThicketTransformer(initLocalTyper: analyzer.Typer) extends TypingTransformer(initLocalTyper) {
    private def expandThicket(t: Tree): List[Tree] = t match {
      case Block(stats, expr) if t.attachments.containsElement(ThicketAttachment) =>
        stats :+ expr
      case _ => t :: Nil
    }

    def apply(tree: Tree): List[Tree] = expandThicket(transform(tree))

    protected def Thicket(stats: List[Tree], expr: Tree): Tree = {
      Block(stats, expr).updateAttachment(ThicketAttachment)
    }
    protected def Thicket(block: Block): Tree = {
      block.updateAttachment(ThicketAttachment)
    }

    override def transform(tree: Tree): Tree = tree match {
      case Block(stats, expr) =>
        val transformedStats = transformTrees(stats)
        val transformedExpr = transform(expr)
        if ((stats eq transformedStats) && (expr eq transformedExpr)) tree
        else {
          val expanded = new mutable.ListBuffer[Tree]
          def expandStats(): Unit = transformedStats.foreach {
            case EmptyTree =>
            case blk @ Block(stats, expr) if blk.attachments.containsElement(ThicketAttachment) =>
              stats.foreach { s => if (s != EmptyTree) expanded += s }
              if (expr != EmptyTree) expanded += expr
            case t =>
              expanded += t
          }
          def expandExpr(): Tree = transformedExpr match {
            case blk @ Block(stats, expr) if blk.attachments.containsElement(ThicketAttachment) =>
              stats.foreach { s => if (s != EmptyTree) expanded += s }
              expr
            case t =>
              t
          }
          expandStats()
          val expr1 = expandExpr()
          treeCopy.Block(tree, expanded.toList, expr1)
        }
      case _ =>
        super.transform(tree)
    }
  }
}

