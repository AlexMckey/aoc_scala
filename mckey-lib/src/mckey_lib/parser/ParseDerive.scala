package mckey_lib.parser

import scala.deriving.Mirror
import scala.quoted.*
import scala.reflect.ClassTag

/** Compile-time Layer 2 derivation for [[Parse]] (`@fmt` + `derives Parse`). */
object ParseDerive:

  def derivedImpl[A: Type](using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*

    Expr.summon[Mirror.Of[A]] match
      case Some('{
            $m: Mirror.ProductOf[A] {
              type MirroredElemLabels = labels
              type MirroredElemTypes = types
            }
          }) =>
        deriveProduct[A, labels, types](m)
      case Some('{
            $m: Mirror.SumOf[A] {
              type MirroredElemLabels = labels
              type MirroredElemTypes = types
            }
          }) =>
        deriveSum[A, labels, types](m)
      case Some(_) =>
        report.errorAndAbort(s"Parse.derived: unsupported Mirror for ${Type.show[A]}")
      case None =>
        report.errorAndAbort(
          s"Parse.derived requires a product or enum with a Mirror. Got: ${Type.show[A]}"
        )

  private enum TItem:
    case Lit(text: String)
    case Field(name: String, spec: Option[String], optional: Boolean)
    case SoftWs

  private def normalizeTemplate(raw: String): String =
    val s =
      if raw.contains('\n') && raw.linesIterator.exists(l => l.trim.startsWith("|")) then raw.stripMargin
      else raw
    val t = if s.startsWith("\n") then s.drop(1) else s
    if t.endsWith("\n") then t.dropRight(1) else t

  private def parseTemplate(fmt0: String): Either[String, List[TItem]] =
    val fmt = normalizeTemplate(fmt0)
    val out = List.newBuilder[TItem]
    val lit = StringBuilder()
    var i = 0

    def flushLit(): Unit =
      if lit.nonEmpty then
        out += TItem.Lit(lit.toString)
        lit.clear()

    while i < fmt.length do
      fmt.charAt(i) match
        case '~' =>
          flushLit()
          out += TItem.SoftWs
          i += 1

        case '{' if i + 1 < fmt.length && fmt.charAt(i + 1) == '{' =>
          lit.append('{')
          i += 2

        case '}' if i + 1 < fmt.length && fmt.charAt(i + 1) == '}' =>
          lit.append('}')
          i += 2

        case '{' =>
          flushLit()
          i += 1
          val start = i
          var depth = 1
          while i < fmt.length && depth > 0 do
            fmt.charAt(i) match
              case '{' =>
                depth += 1
                i += 1
              case '}' =>
                depth -= 1
                if depth > 0 then i += 1
              case _ =>
                i += 1
          if depth != 0 then return Left("unclosed '{...}' in format template")
          val inside = fmt.substring(start, i)
          i += 1
          parseFieldInside(inside) match
            case Left(err) => return Left(err)
            case Right(f)  => out += f

        case '}' =>
          return Left("unmatched '}' in format template (use '}}' for a literal brace)")

        case ch =>
          lit.append(ch)
          i += 1

    flushLit()
    Right(out.result())

  /** Parse `{...}` → name + optional `?` + optional `:spec`.
    *
    * Do not trim the whole inside — trailing spaces after `:` are significant
    * (`{win: }` → whitespace run).
    */
  private def parseFieldInside(inside0: String): Either[String, TItem.Field] =
    if inside0.trim.isEmpty then return Left("empty {} in format template")

    val colon = inside0.indexOf(':')
    val (headRaw, specOpt) =
      if colon < 0 then (inside0, None)
      else
        val specRaw = inside0.substring(colon + 1)
        Sep.parseSpec(specRaw) match
          case Left(err)   => return Left(err)
          case Right(_)    => (inside0.substring(0, colon), Some(specRaw))

    val head = headRaw.trim
    if head == "_" then return Left("{_} is not in v1 — drop junk with a Word field or a combinator")

    val (name, optional) =
      if head.endsWith("?") then (head.dropRight(1).trim, true)
      else (head, false)

    if name.isEmpty then Left("empty field name in {}")
    else Right(TItem.Field(name, specOpt, optional))

  private def deriveProduct[A: Type, Labels: Type, Types: Type](
      mirror: Expr[Mirror.ProductOf[A]]
  )(using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*

    val labels = constLabels[Labels]
    val types = typeList[Types]
    if labels.size != types.size then
      report.errorAndAbort(
        s"Parse.derived internal error: label/type arity mismatch for ${Type.show[A]}"
      )

    val template = readFmtTemplate[A]
    val items = parseTemplate(template) match
      case Left(err) => report.errorAndAbort(s"@fmt template error for ${Type.show[A]}: $err")
      case Right(xs) => xs

    validateFieldNames(items, labels.toSet, Type.show[A])

    val nameToIdx = labels.zipWithIndex.toMap
    val nameToType: Map[String, Type[?]] = labels.zip(types).toMap

    '{
      new Parse[A]:
        def parseFrom(c: Cursor): Either[ParseError, A] =
          ${ emitParse[A](items, labels, nameToIdx, nameToType, mirror, 'c) }
    }

  /** Try each enum case from the same mark with a full rewind.
    *
    * This is not public `|`: a product case may consume a shared prefix
    * (`"move "`) and then fail, and the next case must still see the start.
    */
  private def deriveSum[A: Type, Labels: Type, Types: Type](
      _mirror: Expr[Mirror.SumOf[A]]
  )(using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*
    val labels = constLabels[Labels]
    val types = typeList[Types]
    if labels.size != types.size then
      report.errorAndAbort(s"Parse.derived internal error: sum arity mismatch for ${Type.show[A]}")

    val nameMatchingSingletons = types.zip(labels).collect:
      case (tpe, name) if isSingletonType(tpe) && fmtOn(tpe).isEmpty => name
    val allowInitial =
      nameMatchingSingletons.nonEmpty &&
        nameMatchingSingletons.forall(_.nonEmpty) &&
        nameMatchingSingletons.map(_.charAt(0).toLower).distinct.size == nameMatchingSingletons.size

    val parsers = types.zip(labels).map: (tpe, name) =>
      childParse[A](tpe, name, allowInitial)
    val parsersE = Expr.ofList(parsers)
    val expectedE = Expr(labels.mkString(" | "))
    '{
      new Parse[A]:
        def parseFrom(c: Cursor): Either[ParseError, A] =
          val mark = c.absolutePos
          val ps = $parsersE
          var i = 0
          var last: Either[ParseError, A] | Null = null
          while i < ps.size && (last == null || last.nn.isLeft) do
            c.restore(mark)
            ps(i).parseFrom(c) match
              case Right(v) =>
                last = Right(v)
              case Left(e) =>
                last = Left(e)
                i += 1
          last match
            case null =>
              Left(c.error(s"expected ${$expectedE}"))
            case Right(v) => Right(v)
            case Left(_) =>
              c.restore(mark)
              Left(c.error(s"expected ${$expectedE}"))
    }

  private def isSingletonType(tpe: Type[?])(using Quotes): Boolean =
    import quotes.reflect.*
    tpe match
      case '[t] =>
        val repr = TypeRepr.of[t]
        repr.isSingleton || repr.typeSymbol.caseFields.isEmpty
      case _ => false

  private def childParse[A: Type](tpe: Type[?], label: String, allowInitial: Boolean)(using
      Quotes
  ): Expr[Parse[A]] =
    import quotes.reflect.*
    tpe match
      case '[t] if isSingletonType(tpe) =>
        Expr.summon[ValueOf[t]] match
          case None =>
            report.errorAndAbort(
              s"Cannot materialize enum singleton '$label'. Use `case $label`, not `case $label()`."
            )
          case Some(vo) =>
            readFmtOn[t] match
              case Some(template) =>
                singletonFmtParse[A, t](label, template, vo)
              case None =>
                val lit = Expr(label)
                val head = Expr(label.headOption.map(_.toString).getOrElse(""))
                val initialE = Expr(allowInitial)
                '{
                  Parse.from[A]: c =>
                    val mark = c.absolutePos
                    c.takeWord() match
                      case Left(e) =>
                        c.restore(mark)
                        Left(e)
                      case Right(w) =>
                        val full = w.equalsIgnoreCase($lit)
                        val initial = $initialE && w.length == 1 && w.equalsIgnoreCase($head)
                        if full || initial then Right($vo.value.asInstanceOf[A])
                        else
                          c.restore(mark)
                          Left(c.error(s"expected ${$lit}"))
                }
      case '[t] =>
        Expr.summon[Mirror.ProductOf[t]] match
          case Some('{
                $m: Mirror.ProductOf[t] {
                  type MirroredElemLabels = labs
                  type MirroredElemTypes = tys
                }
              }) =>
            val prod = deriveProduct[t, labs, tys](m)
            '{ $prod.map(x => x.asInstanceOf[A]) }
          case _ =>
            Expr.summon[Parse[t]] match
              case Some(p) => '{ $p.map(x => x.asInstanceOf[A]) }
              case None =>
                report.errorAndAbort(
                  s"Cannot derive Parse for enum case '$label': ${Type.show[t]}. Add @fmt or a given Parse."
                )

  private def singletonFmtParse[A: Type, T: Type](
      label: String,
      template: String,
      vo: Expr[ValueOf[T]]
  )(using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*
    val items = parseTemplate(template) match
      case Left(err) =>
        report.errorAndAbort(s"@fmt template error for enum case '$label': $err")
      case Right(xs) => xs
    val fields = items.collect { case TItem.Field(n, _, _) => n }
    if fields.nonEmpty then
      report.errorAndAbort(
        s"enum singleton '$label' @fmt cannot bind fields (${fields.mkString(", ")}); use a product case"
      )
    '{
      Parse.from[A]: c =>
        ${ emitSingletonLits(items, vo, 'c) }
    }

  private def emitSingletonLits[A: Type, T: Type](
      items: List[TItem],
      vo: Expr[ValueOf[T]],
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, A]] =
    val effects = items.map:
      case TItem.Lit(text) =>
        val litE = Expr(text)
        '{ Parse.lit($litE).parseFrom($c) }
      case TItem.SoftWs =>
        '{ Parse.softWs.parseFrom($c) }
      case TItem.Field(name, _, _) =>
        quotes.reflect.report.errorAndAbort(s"internal: unexpected field '$name' on singleton @fmt")
    val ran = effects.foldLeft[Expr[Either[ParseError, Unit]]]('{ Right(()) }): (acc, e) =>
      '{ $acc.flatMap(_ => $e) }
    '{ $ran.map(_ => $vo.value.asInstanceOf[A]) }

  private def fmtOn(tpe: Type[?])(using Quotes): Option[String] =
    tpe match
      case '[t] => readFmtOn[t]
      case _    => None

  private def readFmtOn[A: Type](using Quotes): Option[String] =
    import quotes.reflect.*
    val repr = TypeRepr.of[A]
    val fmtSym = TypeRepr.of[fmt].typeSymbol

    def extract(term: Term): Option[String] =
      def fromArgs(args: List[Term]): Option[String] =
        args.collectFirst:
          case Literal(StringConstant(s))              => s
          case NamedArg(_, Literal(StringConstant(s))) => s

      term match
        case Apply(_, args)   => fromArgs(args)
        case Typed(inner, _)  => extract(inner)
        case Inlined(_, _, t) => extract(t)
        case _                => None

    def from(sym: Symbol): List[String] =
      if sym.isNoSymbol then Nil
      else
        sym.annotations.flatMap: term =>
          val isFmt =
            term.tpe.typeSymbol == fmtSym ||
              term.tpe.derivesFrom(fmtSym)
          if isFmt then extract(term).toList else Nil

    val owner = repr.typeSymbol.maybeOwner
    val byName = owner.declarations.filter(_.name == repr.typeSymbol.name)

    val values =
      (from(repr.typeSymbol) ++
        from(repr.termSymbol) ++
        from(repr.widen.typeSymbol) ++
        from(repr.dealias.typeSymbol) ++
        from(repr.typeSymbol.companionModule) ++
        from(repr.typeSymbol.companionClass) ++
        from(repr.typeSymbol.moduleClass) ++
        byName.flatMap(from)).distinct

    values match
      case List(s) => Some(s)
      case Nil     => None
      case _       => report.errorAndAbort(s"Multiple @fmt annotations on ${Type.show[A]}")

  private def readFmtTemplate[A: Type](using Quotes): String =
    import quotes.reflect.*
    readFmtOn[A] match
      case Some(s) => s
      case None =>
        TypeRepr.of[A].typeSymbol.caseFields.map(_.name) match
          case List(name) => s"{$name}"
          case _ =>
            report.errorAndAbort(
              s"""@fmt("…") is required to derive Parse for ${Type.show[A]}.
                 |Example:
                 |  @fmt("{field} …")
                 |  case class ${TypeRepr.of[A].typeSymbol.name}(…) derives Parse
                 |A single-field case class may omit @fmt.""".stripMargin
            )

  private def validateFieldNames(items: List[TItem], known: Set[String], typeName: String)(using
      Quotes
  ): Unit =
    import quotes.reflect.*
    val used = items.collect { case TItem.Field(n, _, _) => n }
    val duplicates = used.groupBy(identity).collect { case (n, xs) if xs.size > 1 => n }.toList.sorted
    if duplicates.nonEmpty then
      report.errorAndAbort(
        s"@fmt for $typeName binds field(s) more than once: ${duplicates.mkString(", ")}"
      )
    val unknown = used.filterNot(known).distinct
    if unknown.nonEmpty then
      report.errorAndAbort(
        s"@fmt for $typeName references unknown field(s): ${unknown.mkString(", ")}. Available: ${known.toList.sorted.mkString(", ")}"
      )
    val missing = known.diff(used.toSet)
    if missing.nonEmpty then
      report.errorAndAbort(
        s"@fmt for $typeName must bind all fields; missing: ${missing.toList.sorted.mkString(", ")}"
      )

  private def emitParse[A: Type](
      items: List[TItem],
      labels: List[String],
      nameToIdx: Map[String, Int],
      nameToType: Map[String, Type[?]],
      mirror: Expr[Mirror.ProductOf[A]],
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, A]] =
    import quotes.reflect.*

    enum Step:
      case Effect(expr: Expr[Either[ParseError, Unit]])
      case Bind(idx: Int, expr: Expr[Either[ParseError, Any]])

    val steps = List.newBuilder[Step]
    var i = 0
    while i < items.size do
      items(i) match
        case TItem.Lit(text) =>
          val litE = Expr(text)
          steps += Step.Effect('{ Parse.lit($litE).parseFrom($c) })
          i += 1

        case TItem.SoftWs =>
          steps += Step.Effect('{ Parse.softWs.parseFrom($c) })
          i += 1

        case TItem.Field(name, specOpt, optional) =>
          val idx = nameToIdx(name)
          val declared = nameToType(name)
          val tpe = if optional then optionElemType(declared, name) else declared
          if specOpt.isDefined then requireCollection(tpe, name)
          val nextLit = items.lift(i + 1).collect { case TItem.Lit(t) => t }

          val inner: Expr[Either[ParseError, Any]] =
            (specOpt, nextLit) match
              case (Some(spec), Some(stop)) => collParse(tpe, name, spec, Some(stop), c)
              case (Some(spec), None)       => collParse(tpe, name, spec, None, c)
              case (None, Some(stop))       => valueUntilParse(tpe, name, stop, c)
              case (None, None)             => valueParse(tpe, name, c)

          val bindExpr = if optional then wrapOptional(inner, c) else inner
          steps += Step.Bind(idx, bindExpr)
          if nextLit.isDefined then i += 2 else i += 1

    val n = Expr(labels.size)
    val stepList = steps.result()

    val filled: Expr[Either[ParseError, Array[Any]]] =
      stepList.foldLeft[Expr[Either[ParseError, Array[Any]]]]('{ Right(new Array[Any]($n)) }):
        case (acc, Step.Effect(e)) =>
          '{
            $acc.flatMap { slots =>
              $e.map(_ => slots)
            }
          }
        case (acc, Step.Bind(idx, e)) =>
          val idxE = Expr(idx)
          '{
            $acc.flatMap { slots =>
              $e.map { v =>
                slots($idxE) = v
                slots
              }
            }
          }

    '{
      $filled.map { slots =>
        $mirror.fromProduct(Tuple.fromArray(slots))
      }
    }

  private def optionElemType(tpe: Type[?], name: String)(using Quotes): Type[?] =
    import quotes.reflect.*
    tpe match
      case '[Option[e]] => Type.of[e]
      case '[t] =>
        report.errorAndAbort(
          s"optional field '$name?' must have type Option[…]; got ${Type.show[t]}"
        )

  private def requireCollection(tpe: Type[?], name: String)(using Quotes): Unit =
    import quotes.reflect.*
    tpe match
      case '[List[?]] | '[Vector[?]] | '[Set[?]] | '[Array[?]] => ()
      case '[t] =>
        report.errorAndAbort(
          s"Field '$name: ${Type.show[t]}' uses :separator but is not List/Vector/Set/Array"
        )

  private def wrapOptional(
      inner: Expr[Either[ParseError, Any]],
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, Any]] =
    '{
      val mark = $c.absolutePos
      $inner match
        case Right(v)                         => Right(Some(v): Any)
        case Left(_) if $c.absolutePos == mark => Right(None: Any)
        case Left(e)                          => Left(e)
    }

  private def valueParse(
      tpe: Type[?],
      name: String,
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, Any]] =
    import quotes.reflect.*
    tpe match
      case '[t] =>
        Expr.summon[Parse[t]] match
          case Some(p) =>
            val n = Expr(name)
            '{ Parse.field[t]($n, $p).parseFrom($c).map(x => x: Any) }
          case None =>
            report.errorAndAbort(
              s"No given Parse[${Type.show[t]}] for field '$name'"
            )

  private def valueUntilParse(
      tpe: Type[?],
      name: String,
      stop: String,
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, Any]] =
    import quotes.reflect.*
    tpe match
      case '[t] =>
        Expr.summon[Parse[t]] match
          case Some(p) =>
            val n = Expr(name)
            val s = Expr(stop)
            '{ Parse.field[t]($n, Parse.valueUntil[t]($s)(using $p)).parseFrom($c).map(x => x: Any) }
          case None =>
            report.errorAndAbort(s"No given Parse[${Type.show[t]}] for field '$name'")

  private def collParse(
      tpe: Type[?],
      name: String,
      spec: String,
      stop: Option[String],
      c: Expr[Cursor]
  )(using Quotes): Expr[Either[ParseError, Any]] =
    import quotes.reflect.*
    val n = Expr(name)
    val specE = Expr(spec)

    def listParser[E: Type](p: Expr[Parse[E]]): Expr[Either[ParseError, List[E]]] =
      stop match
        case Some(st) =>
          val stE = Expr(st)
          '{ Parse.field($n, Parse.sepUntil[E]($specE, $stE)(using $p)).parseFrom($c) }
        case None =>
          '{ Parse.field($n, Parse.sepBy($p, $specE)).parseFrom($c) }

    tpe match
      case '[List[e]] =>
        Expr.summon[Parse[e]] match
          case Some(p) => '{ ${ listParser[e](p) }.map(x => x: Any) }
          case None =>
            report.errorAndAbort(s"No Parse for element type of '$name: List[${Type.show[e]}]'")
      case '[Vector[e]] =>
        Expr.summon[Parse[e]] match
          case Some(p) => '{ ${ listParser[e](p) }.map(x => x.toVector: Any) }
          case None =>
            report.errorAndAbort(s"No Parse for element type of '$name: Vector[${Type.show[e]}]'")
      case '[Set[e]] =>
        Expr.summon[Parse[e]] match
          case Some(p) => '{ ${ listParser[e](p) }.map(x => x.toSet: Any) }
          case None =>
            report.errorAndAbort(s"No Parse for element type of '$name: Set[${Type.show[e]}]'")
      case '[Array[e]] =>
        (Expr.summon[Parse[e]], Expr.summon[ClassTag[e]]) match
          case (Some(p), Some(ct)) =>
            '{ ${ listParser[e](p) }.map(x => x.toArray(using $ct): Any) }
          case (None, _) =>
            report.errorAndAbort(s"No Parse for element type of '$name: Array[${Type.show[e]}]'")
          case (_, None) =>
            report.errorAndAbort(s"No ClassTag for element type of '$name: Array[${Type.show[e]}]'")
      case '[t] =>
        report.errorAndAbort(
          s"Field '$name: ${Type.show[t]}' uses :separator but is not List/Vector/Set/Array"
        )

  private def constLabels[Labels: Type](using Quotes): List[String] =
    import quotes.reflect.*
    def loop(t: TypeRepr): List[String] =
      t.dealias match
        case AppliedType(cons, List(h, tl))
            if cons =:= TypeRepr.of[*:] || cons.typeSymbol.fullName == "scala.*:" =>
          constantLabel(h) :: loop(tl)
        case tpe if tpe =:= TypeRepr.of[EmptyTuple] => Nil
        case tpe if tpe.typeSymbol.fullName.endsWith("EmptyTuple") => Nil
        case other => List(constantLabel(other))
    loop(TypeRepr.of[Labels])

  private def constantLabel(using Quotes)(t: quotes.reflect.TypeRepr): String =
    import quotes.reflect.*
    t.dealias match
      case ConstantType(StringConstant(s)) => s
      case ConstantType(c)                 => String.valueOf(c.value)
      case _ =>
        report.errorAndAbort(s"Cannot read MirroredElem label: ${t.show}")

  private def typeList[Types: Type](using Quotes): List[Type[?]] =
    import quotes.reflect.*
    def loop(t: TypeRepr): List[Type[?]] =
      t.dealias match
        case AppliedType(cons, List(h, tl))
            if cons =:= TypeRepr.of[*:] || cons.typeSymbol.fullName == "scala.*:" =>
          h.asType :: loop(tl)
        case tpe if tpe =:= TypeRepr.of[EmptyTuple] => Nil
        case tpe if tpe.typeSymbol.fullName.endsWith("EmptyTuple") => Nil
        case other => List(other.asType)
    loop(TypeRepr.of[Types])
