package aoc_lib.aoc_sol

given defaultConfig: Config = Config()

case class Config():
  private val osPath = Map(
    "linux" -> """/home/alexmckey/Devs/AoC/AoCInput/""",
    "windows" -> """d:/YandexDisk/Devs/AoC/AoCInput/""")
  // Директория с данными по умолчанию
  val dataDir: String = osPath(System.getProperty("os.name")
    .toLowerCase.takeWhile { _ != ' ' })
  // Загрузка данных с сайта
  val loadFromSite: Boolean = false
  // Токен для доступа к AoC API
  val aocToken: Option[String] = None
