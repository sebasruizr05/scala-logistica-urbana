package utils

object Estadisticas {
  def promedio(valores: List[Double]): Double =
    valores.filter(esFinito) match {
      case Nil => 0.0
      case xs  => xs.sum / xs.size
    }

  def promedioInt(valores: List[Int]): Double =
    promedio(valores.map(_.toDouble))

  def redondear(valor: Double, decimales: Int = 2): Double = {
    val factor = math.pow(10, decimales)
    math.round(valor * factor).toDouble / factor
  }

  def porcentaje(parte: Double, total: Double): Double =
    if (total <= 0) 0.0 else redondear((parte / total) * 100.0)

  def contarPor[A, K](datos: List[A])(clave: A => K): List[(K, Int)] =
    datos.groupBy(clave).map { case (k, xs) => (k, xs.size) }.toList

  def topPor[A, B: Ordering](datos: List[A])(valor: A => B): Option[A] =
    datos.sortBy(valor)(using summon[Ordering[B]].reverse).headOption

  private def esFinito(valor: Double): Boolean =
    !valor.isNaN && !valor.isInfinity
}

