package mckey_lib.geometry.grid

sealed trait Box derives CanEqual:
  /** is Box empty */
  def isEmpty: Boolean

  /** is Box nonempty */
  def nonEmpty: Boolean = !isEmpty

  /** Area of the box (as Int). */
  def area: Long

  /** Area of the box (as Long to avoid overflow). */
  def size: Int =
    require(area <= Int.MaxValue, s"Box area is too large for Int: $area")
    area.toInt

  /** Iterator over all region points */
  def iterator: Iterator[Pos]

  /** Check point containment (strictly inclusive boundaries) */
  def contains(p: Pos): Boolean

  /** Check for complete containment of another Box */
  def contains(b: Box): Boolean =
    b match
      case Box.Empty => true
      case nb: Box.NonEmpty =>
        this match
          case Box.Empty => false
          case self: Box.NonEmpty =>
            nb.bl.x >= self.bl.x &&
              nb.ur.x <= self.ur.x &&
              nb.bl.y >= self.bl.y &&
              nb.ur.y <= self.ur.y

  /** Union of two regions into one common enclosing Box. */
  def union(b: Box): Box

  /** Returns the common region, or [[Box.Empty]] when the boxes do not overlap. */
  def intersect(b: Box): Box

  /** Expands this box as needed to include a point. */
  def expandToInclude(p: Pos): Box

  /** Convert Box to Option: Empty => None, NonEmpty => Some */
  def toOption: Option[Box.NonEmpty] =
    this match
      case Box.Empty       => None
      case b: Box.NonEmpty => Some(b)

object Box:

  case object Empty extends Box:
    override def isEmpty: Boolean = true
    override def area: Long = 0L
    override def iterator: Iterator[Pos] = Iterator.empty

    override def contains(p: Pos): Boolean = false

    override def union(b: Box): Box = b

    override def intersect(b: Box): Box = Empty

    override def expandToInclude(p: Pos): Box = NonEmpty(p, p)

    override def toString: String = "[]"

  /** An inclusive bounding rectangle defined by two corners.
   * The rectangle includes all points on its boundaries.
   *
   * @param bottomLeft The bottom-left corner (minimum x and y)
   * @param upperRight The upper-right corner (maximum x and y)
   */
  final case class NonEmpty private[grid](
                                          bottomLeft: Pos,
                                          upperRight: Pos
                                        ) extends Box:
    require(
      bottomLeft.x <= upperRight.x && bottomLeft.y <= upperRight.y,
      s"Invalid Box boundaries: bottomLeft $bottomLeft must be left/below upperRight $upperRight"
    )

    inline def bl: Pos = bottomLeft
    inline def ur: Pos = upperRight
    override def isEmpty: Boolean = false
    override def toString: String = s"[$bl;$ur]"
    def width: Int = ur.x - bl.x + 1
    def height: Int = ur.y - bl.y + 1
    def dimensions: (Int, Int) = width -> height
    override def area: Long = width.toLong * height.toLong

    override def iterator: Iterator[Pos] =
      val (x0, y0) = (bl.x, bl.y)
      val (x1, y1) = (ur.x, ur.y)
      for
        y <- (y0 to y1).iterator
        x <- (x0 to x1).iterator
      yield Pos(x, y)

    override def contains(p: Pos): Boolean =
      p.x >= bl.x && p.x <= ur.x && p.y >= bl.y && p.y <= ur.y

    override def union(b: Box): Box =
      b match
        case Empty => this
        case other: NonEmpty =>
          NonEmpty(bl min other.bl, ur max other.ur)

    override def intersect(b: Box): Box =
      b match
        case Empty => Empty
        case other: NonEmpty =>
          val interMi = bl max other.bl
          val interMa = ur min other.ur
          if interMi.x <= interMa.x && interMi.y <= interMa.y then
            NonEmpty(interMi, interMa)
          else
            Empty

    override def expandToInclude(p: Pos): Box =
      if contains(p) then this
      else NonEmpty(bl min p, ur max p)

  def apply(bottomLeft: Pos, upperRight: Pos): Box =
    if bottomLeft.x <= upperRight.x && bottomLeft.y <= upperRight.y then
      NonEmpty(bottomLeft, upperRight)
    else
      Empty

  def normalized(a: Pos, b: Pos): NonEmpty =
    NonEmpty(a min b, a max b)

  def apply(p: Pos): Box =
    apply(Pos.Zero, p)

  def normalized(p: Pos): NonEmpty =
    normalized(Pos.Zero, p)

  def apply(x0: Int, y0: Int, x1: Int, y1: Int): Box =
    apply(Pos(x0, y0), Pos(x1, y1))

  def normalized(x0: Int, y0: Int, x1: Int, y1: Int): NonEmpty =
    normalized(Pos(x0, y0), Pos(x1, y1))

  def unsafe(bottomLeft: Pos, upperRight: Pos): NonEmpty =
    require(
      bottomLeft.x <= upperRight.x && bottomLeft.y <= upperRight.y,
      s"Invalid Box boundaries: $bottomLeft .. $upperRight"
    )
    NonEmpty(bottomLeft, upperRight)

  /** OPTIMIZED: Computes Bounding Box for any collection of points in ONE pass
   * without heap garbage allocation. Ideal for heavy AoC tasks.
   */
  def bounding(positions: IterableOnce[Pos]): Box =
    val it = positions.iterator
    if !it.hasNext then Empty
    else
      val first = it.next()
      var minX = first.x
      var maxX = first.x
      var minY = first.y
      var maxY = first.y
      while it.hasNext do
        val p = it.next()
        if p.x < minX then minX = p.x else if p.x > maxX then maxX = p.x
        if p.y < minY then minY = p.y else if p.y > maxY then maxY = p.y
      NonEmpty(Pos(minX, minY), Pos(maxX, maxY))

  def boundingOption(positions: IterableOnce[Pos]): Option[NonEmpty] =
    bounding(positions).toOption
