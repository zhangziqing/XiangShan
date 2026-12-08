// SPDX-License-Identifier: MulanPSL-2.0
package xiangshan.macros

import scala.reflect.macros.blackbox

/** Close Storage callbacks over explicit hardware inputs at their call site. */
object IntentionMacros {
  def capture[T: c.WeakTypeTag, R: c.WeakTypeTag](c: blackbox.Context)(f: c.Tree): c.Tree =
    captured(c)(f)

  def foreach[T: c.WeakTypeTag, R: c.WeakTypeTag](c: blackbox.Context)(f: c.Tree): c.Tree = {
    import c.universe._
    q"${c.prefix.tree}.foreachCaptured($f, ${captured(c)(f)})"
  }

  def update[T: c.WeakTypeTag](c: blackbox.Context)(f: c.Tree): c.Tree = {
    import c.universe._
    q"${c.prefix.tree}.updateCaptured($f, ${captured(c)(f)})"
  }

  def updateField[T: c.WeakTypeTag, D: c.WeakTypeTag](c: blackbox.Context)(field: c.Tree, f: c.Tree): c.Tree = {
    import c.universe._
    q"${c.prefix.tree}.updateFieldCaptured($field, $f, ${captured(c)(f)})"
  }

  def foreachField[T: c.WeakTypeTag, D: c.WeakTypeTag, A: c.WeakTypeTag](
    c: blackbox.Context
  )(field: c.Tree, f: c.Tree): c.Tree = {
    import c.universe._
    q"${c.prefix.tree}.foreachFieldCaptured($field, $f, ${captured(c)(f)})"
  }

  private def captured(c: blackbox.Context)(function: c.Tree): c.Tree = {
    import c.universe._
    val dataType = c.mirror.staticClass("chisel3.Data").toType
    val moduleClass = c.mirror.staticClass("chisel3.RawModule")
    val seqClass = typeOf[scala.collection.immutable.Seq[_]].typeSymbol

    // A module helper may hide IO reads. Rebind same-source helpers as local
    // definitions before finding free Data paths, preserving their arguments.
    val definitions = scala.collection.mutable.Map.empty[Symbol, DefDef]
    val values = scala.collection.mutable.Map.empty[Symbol, Tree]
    def valueSymbol(symbol: Symbol): Symbol =
      if (symbol != NoSymbol && symbol.isMethod && symbol.asMethod.isAccessor)
        symbol.asMethod.accessed else symbol
    val helpers = scala.collection.mutable.LinkedHashMap.empty[Symbol, (TermName, DefDef)]
    new Traverser {
      override def traverse(tree: Tree): Unit = {
        tree match {
          case d: DefDef if d.symbol != NoSymbol => definitions(d.symbol) = d
          case v: ValDef if v.symbol != NoSymbol && !v.mods.hasFlag(Flag.MUTABLE) =>
            values(valueSymbol(v.symbol)) = v.rhs
          case _ => ()
        }
        super.traverse(tree)
      }
    }.traverse(c.enclosingUnit.body)
    def literal(tree: Tree, seen: Set[Symbol] = Set.empty): Option[Function] = tree match {
      case f: Function if f.vparams.size == 1 => Some(f)
      case Typed(value, _) => literal(value, seen)
      case _: Ident | Select(_: This, _) =>
        val symbol = valueSymbol(tree.symbol)
        if (seen(symbol)) None else values.get(symbol).flatMap { value =>
          literal(c.typecheck(value.duplicate), seen + symbol)
        }
      case _ => None
    }
    val original = literal(function).map(f => c.typecheck(f.duplicate).asInstanceOf[Function]).getOrElse {
      // Opaque function values can still be closed over their explicit argument.
      // Hardware captures in same-source stable lambdas are expanded above.
      val argument = TermName(c.freshName("argument"))
      val input = function.tpe.baseType(typeOf[Function1[_, _]].typeSymbol).typeArgs.head
      c.typecheck(q"($argument: $input) => $function($argument)").asInstanceOf[Function]
    }
    def findHelpers(tree: Tree): Vector[(Symbol, DefDef)] = {
      val found = scala.collection.mutable.LinkedHashMap.empty[Symbol, DefDef]
      new Traverser {
        override def traverse(tree: Tree): Unit = {
          tree match {
            case s @ Select(_: This, _) if s.symbol != NoSymbol &&
                s.symbol.isMethod && !s.symbol.asMethod.isAccessor &&
                s.qualifier.tpe != null && s.qualifier.tpe.baseClasses.contains(moduleClass) =>
              definitions.get(s.symbol).foreach { definition =>
                found(s.symbol) = definition
              }
            case _ => ()
          }
          super.traverse(tree)
        }
      }.traverse(tree)
      found.toVector
    }
    // Chisel operation macros insert singleton result ascriptions. Widen those
    // inferred Data types before retyping, so they cannot retain old local symbols.
    val rebindTypes = new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case Typed(value, tpt) if tpt.tpe != null && tpt.tpe <:< dataType =>
          Typed(transform(value), TypeTree(tpt.tpe.widen))
        case _ => super.transform(tree)
      }
    }
    val localize = new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case _: Select | _: Ident if helpers.contains(tree.symbol) => Ident(helpers(tree.symbol)._1)
        case _ => super.transform(tree)
      }
    }
    var localized = original
    var dependencies = findHelpers(localized.body)
    while (dependencies.nonEmpty) {
      val additions = dependencies.filterNot { case (symbol, _) => helpers.contains(symbol) }
      additions.foreach { case (symbol, definition) =>
        helpers(symbol) = TermName(c.freshName(definition.name.toString)) -> definition
      }
      val localDefinitions = additions.map { case (symbol, definition) =>
        DefDef(Modifiers(), helpers(symbol)._1, definition.tparams, definition.vparamss,
          definition.tpt, definition.rhs)
      }.toList
      val body = localize.transform(Block(localDefinitions, localized.body))
      val callback = treeCopy.Function(localized, localized.vparams, body)
      localized = c.typecheck(c.untypecheck(rebindTypes.transform(callback.duplicate))).asInstanceOf[Function]
      dependencies = findHelpers(localized.body)
    }
    val bound = scala.collection.mutable.Set[Symbol](localized.vparams.head.symbol)
    new Traverser {
      override def traverse(tree: Tree): Unit = {
        tree match {
          case d: DefTree if d.symbol != NoSymbol => bound += d.symbol
          case _ => ()
        }
        super.traverse(tree)
      }
    }.traverse(localized.body)
    def dependsOnLocal(tree: Tree): Boolean = {
      var local = false
      new Traverser {
        override def traverse(tree: Tree): Unit = {
          if (bound(tree.symbol)) local = true
          if (!local) super.traverse(tree)
        }
      }.traverse(tree)
      local
    }
    def stablePath(tree: Tree): Boolean = tree match {
      case _: This => true
      case i: Ident => i.symbol.isTerm && i.symbol.asTerm.isStable
      case s: Select => s.symbol.isTerm && s.symbol.asTerm.isStable && stablePath(s.qualifier)
      case _ => false
    }
    def path(tree: Tree): List[Symbol] = tree match {
      case s: Select => path(s.qualifier) :+ s.symbol
      case _ => List(tree.symbol)
    }
    val inputs = scala.collection.mutable.ArrayBuffer.empty[Tree]
    val paths = scala.collection.mutable.ArrayBuffer.empty[List[Symbol]]
    val environment = TermName(c.freshName("environment"))
    val entry = TermName(c.freshName("entry"))
    val rewritten = new Transformer {
      override def transform(tree: Tree): Tree = {
        val tpe = Option(tree.tpe).getOrElse(NoType)
        val seq = if (tpe == NoType) NoType else tpe.baseType(seqClass)
        val data = tpe != NoType && tpe <:< dataType
        val collection = seq != NoType && seq.typeArgs.headOption.exists(_ <:< dataType)
        if ((data || collection) && stablePath(tree) && !dependsOnLocal(tree)) {
          val key = path(tree)
          var index = paths.indexOf(key)
          if (index < 0) {
            index = inputs.size
            paths += key
            inputs += (if (data) q"_root_.scala.Vector[_root_.chisel3.Data]($tree)" else q"$tree.toVector")
          }
          if (data) q"$environment($index).head.asInstanceOf[${tpe.widen}]"
          else q"$environment($index).map(_.asInstanceOf[${seq.typeArgs.head}])"
        } else tree match {
          case i: Ident if i.symbol == localized.vparams.head.symbol => Ident(entry)
          case _ => super.transform(tree)
        }
      }
    }.transform(localized.body)
    val callback = q"($entry: ${localized.vparams.head.tpt}, $environment: _root_.scala.Vector[_root_.scala.Vector[_root_.chisel3.Data]]) => $rewritten"
    c.untypecheck(rebindTypes.transform(
      q"_root_.utils.QueueModel.IntentionFunctionCapture.grouped(_root_.scala.Vector(..$inputs), $callback)"))
  }
}
