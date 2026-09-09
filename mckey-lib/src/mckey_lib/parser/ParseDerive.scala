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
    case Field(name: String, spec: Option[String])
    case SoftWs

  private case class FmtAnn(template: String, margin: Boolean)

  private def hasMarginMarker(lf: String): Boolean =
    lf.linesIterator.exists(l => l.trim.startsWith("|"))

  private def normalizeTemplate(raw: String, margin: Boolean): String =
    val lf = raw.replace("\r\n", "\n").replace('\r', '\n')
    val s = if margin then lf.stripMargin else lf
    val t = if s.startsWith("\n") then s.drop(1) else s
    if t.endsWith("\n") then t.dropRight(1) else t

  private def parseTemplate(fmt0: String, margin: Boolean = false): Either[String, List[TItem]] =
    val fmt = normalizeTemplate(fmt0, margin)
    val out = List.newBuilder[TItem]
    val lit = StringBuilder()
    var i = 0

    def flushLit(): Unit =
      if lit.nonEmpty then
        out += TItem.Lit(lit.toString)
        lit.clear()

    while i < fmt.length do
      fmt.charAt(i) match
        case '~' if i + 1 < fmt.length && fmt.charAt(i + 1) == '~' =>
          lit.append('~')
          i += 2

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
          scanFieldClose(fmt, i) match
            case Left(err) => return Left(err)
            case Right(close) =>
              val inside = fmt.substring(i, close)
              i = close + 1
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

  /** Index of the `}` that closes a `{...}` field starting at `from`.
    * Quotes and backslash escapes inside the field are respected so a spec
    * like `'}'` is not treated as the closer. An unquoted `{` still raises
    * depth (`{name:{inner}}`); a quoted `{` / `}` does not (`{xs:'{'}`).
    */
  private def scanFieldClose(fmt: String, from: Int): Either[String, Int] =
    var i = from
    var depth = 1
    var quote: Char = 0
    var escaped = false
    while i < fmt.length && depth > 0 do
      val ch = fmt.charAt(i)
      if quote != 0 then
        if escaped then
          escaped = false
          i += 1
        else if ch == '\\' then
          escaped = true
          i += 1
        else if ch == quote then
          quote = 0
          i += 1
        else
          i += 1
      else
        ch match
          case '\'' | '"' =>
            quote = ch
            i += 1
          case '{' =>
            depth += 1
            i += 1
          case '}' =>
            depth -= 1
            if depth > 0 then i += 1
          case _ =>
            i += 1
    if quote != 0 then Left("unclosed quote in format field")
    else if depth != 0 then Left("unclosed '{...}' in format template")
    else Right(i)

  /** Parse `{...}` → name + optional `:spec`.
    *
    * Do not trim the whole inside — trailing spaces after `:` are significant
    * (`{win: }` is an exact single-space separator).
    */
  private def parseFieldInside(inside0: String): Either[String, TItem.Field] =
    if inside0.trim.isEmpty then return Left("empty {} in format template")

    val colon = inside0.indexOf(':')
    val (headRaw, specOpt) =
      if colon < 0 then (inside0, None)
      else
        val specRaw = inside0.substring(colon + 1)
        Sep.parseSpec(specRaw) match
          case Left(err) => return Left(err)
          case Right(_)  => (inside0.substring(0, colon), Some(specRaw))

    val head = headRaw.trim
    if head == "_" then return Left("{_} is not in v1 — drop junk with a Word field or a combinator")
    if head.endsWith("?") then
      return Left("optional fields ({name?}) are not supported; use Parse.opt at Layer 3")

    if head.isEmpty then Left("empty field name in {}")
    else Right(TItem.Field(head, specOpt))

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

    val fmtAnn = readFmtTemplate[A]
    val items = parseTemplate(fmtAnn.template, fmtAnn.margin) match
      case Left(err) => report.errorAndAbort(s"@fmt template error for ${Type.show[A]}: $err")
      case Right(xs) => xs

    validateFieldNames(items, labels.toSet, Type.show[A])
    val nameToType: Map[String, Type[?]] = labels.zip(types).toMap
    validateCollectionSpecs(items, nameToType, Type.show[A])
    validateUnboundedBoundaries(items, nameToType, Type.show[A])
    warnAdjacentNumericFields(items, nameToType, Type.show[A])

    val nameToIdx = labels.zipWithIndex.toMap
    emitProduct[A](items, labels, nameToIdx, nameToType, mirror)

  /** Try each enum case from the same mark with a full rewind.
    *
    * This is not public `|`: a product case may consume a shared prefix
    * (`"move "`) and then fail, and the next case must still see the start.
    * On total failure the cursor is restored to the farthest *consumption*,
    * which may belong to a different case than the best diagnostic error.
    */
  private def deriveSum[A: Type, Labels: Type, Types: Type](
      _mirror: Expr[Mirror.SumOf[A]]
  )(using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*
    val labels = constLabels[Labels]
    val types = typeList[Types]
    if labels.size != types.size then
      report.errorAndAbort(s"Parse.derived internal error: sum arity mismatch for ${Type.show[A]}")

    warnPrefixConflicts(TypeRepr.of[A].typeSymbol.name, types.zip(labels))

    val parsers = types.zip(labels).map: (tpe, name) =>
      childParse[A](tpe, name)
    val parsersE = Expr.ofList(parsers)
    val expectedE = Expr(labels.mkString(" | "))
    '{
      new Parse[A]:
        private val cases: List[Parse[A]] = $parsersE
        def parseFrom(c: Cursor): Either[ParseError, A] =
          val mark = c.absolutePos
          val ps = cases
          var i = 0
          var result: Either[ParseError, A] | Null = null
          var bestError: ParseError | Null = null
          var committedTo = mark
          while i < ps.size && result == null do
            c.restore(mark)
            ps(i).parseFrom(c) match
              case Right(v) =>
                result = Right(v)
              case Left(e) =>
                val consumedTo = c.absolutePos
                if consumedTo > committedTo then committedTo = consumedTo
                bestError = Parse.betterError(bestError, e)
                i += 1
          result match
            case Right(v) => Right(v)
            case _ =>
              if bestError != null && (committedTo > mark || bestError.nn.offset > mark) then
                c.restore(committedTo)
                Left(bestError.nn)
              else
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

  private def childParse[A: Type](tpe: Type[?], label: String)(using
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
              case Some(ann) =>
                singletonFmtParse[A, t](label, ann, vo)
              case None =>
                val lit = Expr(label)
                '{
                  Parse.from[A]: c =>
                    val mark = c.absolutePos
                    c.takeWordHere() match
                      case Left(e) =>
                        Left(e)
                      case Right(w) =>
                        if w.equalsIgnoreCase($lit) then Right($vo.value.asInstanceOf[A])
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
      ann: FmtAnn,
      vo: Expr[ValueOf[T]]
  )(using Quotes): Expr[Parse[A]] =
    import quotes.reflect.*
    val items = parseTemplate(ann.template, ann.margin) match
      case Left(err) =>
        report.errorAndAbort(s"@fmt template error for enum case '$label': $err")
      case Right(xs) => xs
    val fields = items.collect { case TItem.Field(n, _) => n }
    if fields.nonEmpty then
      report.errorAndAbort(
        s"enum singleton '$label' @fmt cannot bind fields (${fields.mkString(", ")}); use a product case"
      )
    val hasMandatoryInput = items.exists:
      case TItem.Lit(text) => text.nonEmpty
      case _               => false
    if !hasMandatoryInput then
      report.errorAndAbort(
        s"enum singleton '$label' @fmt must consume at least one literal character"
      )
    val parsers = items.map:
      case TItem.Lit(text) =>
        val litE = Expr(text)
        '{ Parse.lit($litE) }
      case TItem.SoftWs =>
        '{ Parse.softWs }
      case TItem.Field(name, _) =>
        quotes.reflect.report.errorAndAbort(s"internal: unexpected field '$name' on singleton @fmt")
    val parsersE = Expr.ofList(parsers)
    '{
      new Parse[A]:
        private val parts: List[Parse[Unit]] = $parsersE
        def parseFrom(c: Cursor): Either[ParseError, A] =
          val it = parts.iterator
          var err: Either[ParseError, A] | Null = null
          while it.hasNext && err == null do
            it.next().parseFrom(c) match
              case Left(e)  => err = Left(e)
              case Right(_) => ()
          err match
            case null     => Right($vo.value.asInstanceOf[A])
            case Left(e)  => Left(e)
            case Right(_) => Right($vo.value.asInstanceOf[A])
    }

  private def fmtOn(tpe: Type[?])(using Quotes): Option[FmtAnn] =
    tpe match
      case '[t] => readFmtOn[t]
      case _    => None

  private def readFmtOn[A: Type](using Quotes): Option[FmtAnn] =
    import quotes.reflect.*
    val repr = TypeRepr.of[A]
    val fmtSym = TypeRepr.of[fmt].typeSymbol

    def extract(term: Term): Option[FmtAnn] =
      def fromArgs(args: List[Term]): Option[FmtAnn] =
        var template: Option[String] = None
        var margin = false
        args.foreach:
          case Literal(StringConstant(s)) =>
            template = Some(s)
          case NamedArg(_, Literal(StringConstant(s))) =>
            template = template.orElse(Some(s))
          case Literal(BooleanConstant(b)) =>
            margin = b
          case NamedArg(name, Literal(BooleanConstant(b))) if name == "margin" =>
            margin = b
          case _ => ()
        template.map(FmtAnn(_, margin))

      term match
        case Apply(_, args)   => fromArgs(args)
        case Typed(inner, _)  => extract(inner)
        case Inlined(_, _, t) => extract(t)
        case _                => None

    def from(sym: Symbol): List[FmtAnn] =
      if sym.isNoSymbol then Nil
      else
        sym.annotations.flatMap: term =>
          val isFmt =
            term.tpe.typeSymbol == fmtSym ||
              term.tpe.derivesFrom(fmtSym)
          if isFmt then extract(term).toList else Nil

    val values =
      (from(repr.typeSymbol) ++
        from(repr.termSymbol) ++
        from(repr.typeSymbol.moduleClass)).distinct

    values match
      case List(ann) =>
        if ann.margin then
          val lf = ann.template.replace("\r\n", "\n").replace('\r', '\n')
          if !hasMarginMarker(lf) then
            report.errorAndAbort(
              s"@fmt for ${Type.show[A]}: margin = true requires a | margin marker on at least one line"
            )
        Some(ann)
      case Nil => None
      case _   => report.errorAndAbort(s"Multiple @fmt annotations on ${Type.show[A]}")

  private def readFmtTemplate[A: Type](using Quotes): FmtAnn =
    import quotes.reflect.*
    readFmtOn[A] match
      case Some(ann) => ann
      case None =>
        TypeRepr.of[A].typeSymbol.caseFields.map(_.name) match
          case List(name) => FmtAnn(s"{$name}", margin = false)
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
    val used = items.collect { case TItem.Field(n, _) => n }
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

  /** Layer-1 separator ladder is not used inside a mixed @fmt template. */
  private def validateCollectionSpecs(
      items: List[TItem],
      nameToType: Map[String, Type[?]],
      typeName: String
  )(using Quotes): Unit =
    import quotes.reflect.*
    val solo = isSoloCollectionTemplate(items, nameToType)
    items.foreach:
      case TItem.Field(name, None) if isCollectionType(nameToType(name)) && !solo =>
        report.errorAndAbort(
          s"@fmt for $typeName: collection field '$name' needs an explicit :spec (:line, :blocks, :hws, :glued, :comma, or a literal); the Layer 1 separator ladder is not used inside @fmt"
        )
      case _ => ()

  /** Unbounded fields (Word/Line/Rest/Grid/collections) isolate to the next
    * template literal. `~` or another field is not a boundary.
    */
  private def validateUnboundedBoundaries(
      items: List[TItem],
      nameToType: Map[String, Type[?]],
      typeName: String
  )(using Quotes): Unit =
    import quotes.reflect.*
    items.zipWithIndex.foreach:
      case (TItem.Field(name, specOpt), i) if specOpt.isDefined || !isBoundedLeaf(nameToType(name)) =>
        items.lift(i + 1) match
          case None => ()
          case Some(TItem.Lit(t)) if t.nonEmpty => ()
          case Some(TItem.Lit(_)) =>
            report.errorAndAbort(
              s"@fmt for $typeName: unbounded field '$name' must be followed by a non-empty literal boundary"
            )
          case Some(TItem.SoftWs) =>
            val extra =
              if isCollectionType(nameToType(name)) then ", or use :glued"
              else ", or use a Layer-3 parser"
            report.errorAndAbort(
              s"@fmt for $typeName: unbounded field '$name' must be followed by a non-empty literal, not ~ (move optional whitespace after a mandatory literal$extra)"
            )
          case Some(TItem.Field(other, _)) =>
            report.errorAndAbort(
              s"@fmt for $typeName: unbounded field '$name' must be followed by a non-empty literal boundary (next is {$other})"
            )
      case _ => ()

  private def isSoloCollectionTemplate(items: List[TItem], nameToType: Map[String, Type[?]])(using
      Quotes
  ): Boolean =
    items match
      case List(TItem.Field(name, None)) => isCollectionType(nameToType(name))
      case _                             => false

  private def isCollectionType(tpe: Type[?])(using Quotes): Boolean =
    tpe match
      case '[List[?]] | '[Vector[?]] | '[Set[?]] | '[Array[?]] => true
      case _                                                   => false

  /** Bounded leaves stop on their own; they are not sliced to the next literal.
    *
    * Boundedness is [[SelfDelimited]], not the mere existence of `Parse`. Unbounded
    * text (`Word` / `Line` / `Rest`), `Boolean`, grids, collections, and derived
    * word-matching enums isolate to the next template literal.
    */
  private def isBoundedLeaf(tpe: Type[?])(using Quotes): Boolean =
    tpe match
      case '[t] => Expr.summon[SelfDelimited[t]].isDefined
      case _    => false

  private def isNumericSelfDelimited(tpe: Type[?])(using Quotes): Boolean =
    tpe match
      case '[Int] | '[Long] | '[Double] | '[BigInt] => true
      case '[Digits] | '[Bits]                      => true
      case _                                        => false

  private def showType(tpe: Type[?])(using Quotes): String =
    tpe match
      case '[t] => Type.show[t]
      case _    => "?"

  /** Warn when two known numeric self-delimited fields sit next to each other
    * with no non-empty literal between them. Not a general ambiguity check.
    */
  private def warnAdjacentNumericFields(
      items: List[TItem],
      nameToType: Map[String, Type[?]],
      typeName: String
  )(using Quotes): Unit =
    import quotes.reflect.*
    var pending: Option[(String, Type[?])] = None
    items.foreach:
      case TItem.SoftWs => ()
      case TItem.Lit(t) if t.isEmpty => ()
      case TItem.Lit(_) => pending = None
      case TItem.Field(name, _) =>
        val tpe = nameToType(name)
        pending match
          case Some((prev, prevT))
              if isNumericSelfDelimited(prevT) && isNumericSelfDelimited(tpe) =>
            report.warning(
              s"@fmt for $typeName: field '$prev' (${showType(prevT)}) is adjacent to '$name' (${showType(tpe)}); " +
                s"\"12\" is consumed by '$prev'. Put a literal between them ({$prev},{$name})"
            )
          case _ => ()
        pending = Some((name, tpe))

  /** Warn only for all-literal singleton templates. Product cases rewind on
    * failure, so a shared lead (`"move "`) is not silent shadowing.
    */
  private def warnPrefixConflicts(enumName: String, cases: List[(Type[?], String)])(using
      Quotes
  ): Unit =
    import quotes.reflect.*
    val leads = cases.flatMap: (tpe, label) =>
      fmtOn(tpe).filter(isAllLiteralFmt).map: ann =>
        (label, normalizeTemplate(ann.template, ann.margin), templateLead(ann))
    var i = 0
    while i < leads.size do
      var j = i + 1
      while j < leads.size do
        val (ni, fi, li) = leads(i)
        val (nj, fj, lj) = leads(j)
        if li.nonEmpty && lj.startsWith(li) then
          report.warning(
            s"enum '$enumName' — case '$ni' (@fmt(\"$fi\")) is a prefix of '$nj' (@fmt(\"$fj\")); " +
              s"'$nj' may be shadowed — put the longer case first"
          )
        j += 1
      i += 1

  private def isAllLiteralFmt(ann: FmtAnn): Boolean =
    parseTemplate(ann.template, ann.margin) match
      case Right(items) => items.forall:
        case TItem.Field(_, _) => false
        case _                 => true
      case Left(_) => false

  private def templateLead(ann: FmtAnn): String =
    parseTemplate(ann.template, ann.margin) match
      case Left(_) => ""
      case Right(items) =>
        val sb = StringBuilder()
        var continue = true
        val it = items.iterator
        while continue && it.hasNext do
          it.next() match
            case TItem.Lit(t) => sb.append(t)
            case TItem.SoftWs | TItem.Field(_, _) => continue = false
        sb.toString

  private def emitProduct[A: Type](
      items: List[TItem],
      labels: List[String],
      nameToIdx: Map[String, Int],
      nameToType: Map[String, Type[?]],
      mirror: Expr[Mirror.ProductOf[A]]
  )(using Quotes): Expr[Parse[A]] =
    val steps = List.newBuilder[(Int, Expr[Parse[Any]])]
    var i = 0
    while i < items.size do
      items(i) match
        case TItem.Lit(text) =>
          val litE = Expr(text)
          steps += ((-1, '{ Parse.lit($litE).map(_ => (): Any) }))
          i += 1

        case TItem.SoftWs =>
          steps += ((-1, '{ Parse.softWs.map(_ => (): Any) }))
          i += 1

        case TItem.Field(name, specOpt) =>
          val idx = nameToIdx(name)
          val tpe = nameToType(name)
          if specOpt.isDefined then requireCollection(tpe, name)
          val nextLit = items.lift(i + 1).collect { case TItem.Lit(t) if t.nonEmpty => t }
          val isolate = nextLit.isDefined && (specOpt.isDefined || !isBoundedLeaf(tpe))

          val parser: Expr[Parse[Any]] =
            (specOpt, nextLit, isolate) match
              case (Some(spec), Some(stop), _) => collParser(tpe, name, spec, Some(stop))
              case (Some(spec), None, _)       => collParser(tpe, name, spec, None)
              case (None, Some(stop), true)    => valueUntilParser(tpe, name, stop)
              case _                           => valueParser(tpe, name)

          steps += ((idx, parser))
          if isolate then i += 2 else i += 1

    val n = Expr(labels.size)
    val builtSteps = steps.result()
    val idxs = Expr(builtSteps.map(_._1))
    val parsersE = Expr.ofList(builtSteps.map(_._2))
    '{
      new Parse[A]:
        private val stepIdx: List[Int] = $idxs
        private val stepPs: List[Parse[Any]] = $parsersE
        def parseFrom(c: Cursor): Either[ParseError, A] =
          // Every field index is written: validateFieldNames bound them at compile time.
          val slots = new Array[Any]($n)
          val ix = stepIdx.iterator
          val ps = stepPs.iterator
          var err: ParseError | Null = null
          while err == null && ps.hasNext do
            val idx = ix.next()
            ps.next().parseFrom(c) match
              case Left(e) =>
                err = e
              case Right(v) =>
                if idx >= 0 then slots(idx) = v
          err match
            case null => Right($mirror.fromProduct(Tuple.fromArray(slots)))
            case e    => Left(e)
    }

  private def requireCollection(tpe: Type[?], name: String)(using Quotes): Unit =
    import quotes.reflect.*
    tpe match
      case '[List[?]] | '[Vector[?]] | '[Set[?]] | '[Array[?]] => ()
      case '[t] =>
        report.errorAndAbort(
          s"Field '$name: ${Type.show[t]}' uses :separator but is not List/Vector/Set/Array"
        )

  private def valueParser(tpe: Type[?], name: String)(using Quotes): Expr[Parse[Any]] =
    import quotes.reflect.*
    tpe match
      case '[t] =>
        Expr.summon[Parse[t]] match
          case Some(p) =>
            val n = Expr(name)
            '{ Parse.field[t]($n, $p).map(x => x: Any) }
          case None =>
            report.errorAndAbort(
              s"No given Parse[${Type.show[t]}] for field '$name'"
            )

  private def valueUntilParser(tpe: Type[?], name: String, stop: String)(using
      Quotes
  ): Expr[Parse[Any]] =
    import quotes.reflect.*
    tpe match
      case '[t] =>
        Expr.summon[Parse[t]] match
          case Some(p) =>
            val n = Expr(name)
            val s = Expr(stop)
            '{ Parse.field[t]($n, Parse.valueUntil[t]($s)(using $p)).map(x => x: Any) }
          case None =>
            report.errorAndAbort(s"No given Parse[${Type.show[t]}] for field '$name'")

  private def collParser(
      tpe: Type[?],
      name: String,
      spec: String,
      stop: Option[String]
  )(using Quotes): Expr[Parse[Any]] =
    import quotes.reflect.*
    val n = Expr(name)
    val specE = Expr(spec)

    def listParser[E: Type](p: Expr[Parse[E]]): Expr[Parse[List[E]]] =
      stop match
        case Some(st) =>
          val stE = Expr(st)
          '{ Parse.field($n, Parse.sepUntil[E]($specE, $stE)(using $p)) }
        case None =>
          '{ Parse.field($n, Parse.sepBy($p, $specE)) }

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
