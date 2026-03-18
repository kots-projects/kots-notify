object ScalacOptions {

  private val Strict = List("-deprecation", "-feature", "-unchecked", "-Werror", "-Wvalue-discard")

  def forVersion(version: String): List[String] =
    if (version.startsWith("3")) Strict ++ List("-Wunused:all")
    else Strict ++ List("-Ytasty-reader", "-Xlint:-byname-implicit,_", "-Wunused:imports,privates,locals,implicits,nowarn", "-Wdead-code")
}
