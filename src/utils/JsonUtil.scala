package utils

object JsonUtil {
  def texto(valor: String): String =
    "\"" + Option(valor).getOrElse("").flatMap(escapar) + "\""

  def numero(valor: Double): String =
    if (!valor.isNaN && !valor.isInfinity) BigDecimal(valor).setScale(2, BigDecimal.RoundingMode.HALF_UP).toString else "0"

  def entero(valor: Int): String =
    valor.toString

  def booleano(valor: Boolean): String =
    valor.toString

  def arreglo(valores: List[String]): String =
    valores.mkString("[", ",", "]")

  def campo(nombre: String, valorJson: String): String =
    s"${texto(nombre)}:$valorJson"

  def objeto(campos: List[(String, String)]): String =
    campos.map { case (nombre, valor) => campo(nombre, valor) }.mkString("{", ",", "}")

  def paresTextoNumero(datos: List[(String, Double)]): String =
    arreglo(datos.map { case (k, v) => objeto(List("nombre" -> texto(k), "valor" -> numero(v))) })

  def paresTextoEntero(datos: List[(String, Int)]): String =
    arreglo(datos.map { case (k, v) => objeto(List("nombre" -> texto(k), "valor" -> entero(v))) })

  private def escapar(caracter: Char): String =
    caracter match {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case c    => c.toString
    }
}
