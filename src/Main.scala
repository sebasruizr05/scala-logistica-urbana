import data.DatosPrueba
import services.ReporteService

object Main extends App {
  val reporteJson = ReporteService.generar(DatosPrueba.operacion)

  println(reporteJson)
}
