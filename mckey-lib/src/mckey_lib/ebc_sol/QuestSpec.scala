package mckey_lib.ebc_sol

/** Pure definition of one Everybody Codes quest, without run or file IO. */
trait QuestSpec:
  def id: QuestId

  def part1: PartSpec

  /** Declared parts, in order.
    *
    * `part1` is required. A public `part2` or `part3` member is included when
    * the quest defines it, so a part whose statement does not exist yet has
    * no placeholder.
    */
  final def parts: List[(Int, PartSpec)] =
    (1 -> part1) :: List(2, 3).flatMap(definedPart)

  /** A public zero-arg `part2` or `part3` on the quest class. The member stays
    * off [[QuestSpec]] so defining it needs no `override`.
    */
  private def definedPart(n: Int): Option[(Int, PartSpec)] =
    val name = s"part$n"
    val method = Iterator
      .iterate(getClass: Class[?])(_.getSuperclass)
      .takeWhile(_ != null)
      .flatMap(_.getDeclaredMethods)
      .find(m => m.getName == name && m.getParameterCount == 0 && classOf[PartSpec].isAssignableFrom(m.getReturnType))
    method.map(m => n -> m.invoke(this).asInstanceOf[PartSpec])
