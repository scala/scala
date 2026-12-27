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

import scala.collection.mutable
import scala.reflect.internal.Flags._

trait Lifter extends ExprBuilder {
  import global._

  /**
   * Identify the local vals and vars that are declared in some state but used in another state.
   *
   * These will need to be lifted to fields of the state machine. Local methods, classes and objects need no
   * lifting: lambdalift has already made them members, passing them the locals that they refer to.
   */
  def liftables(asyncStates: List[AsyncState]): List[Tree] = {
    val defs: mutable.LinkedHashMap[ValDef, Int] = {
      /** Collect the ValDefs directly enclosed within `t` that have the same owner */
      object traverser extends Traverser {
        val childDefs = mutable.ArrayBuffer[ValDef]()
        override def traverse(tree: Tree): Unit = tree match {
          case _: LabelDef => super.traverse(tree)
          case vd: ValDef => childDefs += vd
          case _: DefTree =>
            abort("Unexpected local definition in an async block after lambdalift: " + tree)
          case _: Function =>
          case _ =>
            super.traverse(tree)
        }
      }

      val result = mutable.LinkedHashMap[ValDef, Int]()

      for (asyncState <- asyncStates) {
        traverser.childDefs.clear()
        traverser.traverse(Block(asyncState.stats, EmptyTree))
        for (defTree <- traverser.childDefs) {
          result(defTree) = asyncState.state
        }
      }
      result
    }

    // In which block are these symbols defined?
    val symToDefiningState: mutable.LinkedHashMap[Symbol, Int] = defs.map {
      case (k, v) => (k.symbol, v)
    }

    // The definitions trees
    val symToTree: mutable.LinkedHashMap[Symbol, ValDef] = defs.map {
      case (k, _) => (k.symbol, k)
    }

    // The references from the RHS of each definition, which stays in the state that defines it
    val defSymToReferenced: mutable.LinkedHashMap[Symbol, List[Symbol]] = defs.map {
      case (tree, _) => (tree.symbol, tree.collect {
        case rt: RefTree if symToDefiningState.contains(rt.symbol) => rt.symbol
      })
    }

    // The direct references of each block, excluding references of `DefTree`-s which
    // are already accounted for.
    val stateIdToDirectlyReferenced: mutable.LinkedHashMap[Int, List[Symbol]] = {
      val refs: List[(Int, Symbol)] = asyncStates.flatMap(
        asyncState => asyncState.stats.filterNot(t => t.isDef && !isLabel(t.symbol)).flatMap(_.collect {
          case rt: RefTree
            if symToDefiningState.contains(rt.symbol) => (asyncState.state, rt.symbol)
        })
      )
      toMultiMap(refs)
    }

    val liftableSyms: mutable.LinkedHashSet[Symbol] = {
      // Definitions referred to from statements of other states...
      val liftableStatementRefs: Iterator[Symbol] = stateIdToDirectlyReferenced.iterator.flatMap {
        case (i, syms) => syms.filter(sym => symToDefiningState(sym) != i)
      }
      // ... and from the RHS of definitions in other states
      val liftableRefsOfDefTrees = defSymToReferenced.iterator.flatMap {
        case (referee, referents) => referents.filter(sym => symToDefiningState(sym) != symToDefiningState(referee))
      }
      mutable.LinkedHashSet.empty[Symbol] ++= liftableStatementRefs ++= liftableRefsOfDefTrees
    }
    val changer = new ChangeOwnerTraverser(currentTransformState.applySym, currentTransformState.stateMachineClass)
    liftableSyms.iterator.map(symToTree).map {
      vd =>
        val sym = vd.symbol
        changer.change(sym)
        val isLazy = sym.isLazy
        sym.setFlag(STABLE)
        if (currentTransformState.exteralFsmSelfParam == NoSymbol)
          sym.setFlag(PRIVATE | LOCAL)

        if (isLazy) sym.resetFlag(LAZY)
        sym.setFlag(MUTABLE)
        sym.setName(currentTransformState.name.freshenIfNeeded(sym.name.toTermName))
        sym.setInfo(sym.info.deconst)
        atPos(vd.pos)(treeCopy.ValDef(vd, Modifiers(sym.flags), sym.name, TypeTree(sym.info).setPos(vd.pos), EmptyTree))
    }.toList
  }
}
