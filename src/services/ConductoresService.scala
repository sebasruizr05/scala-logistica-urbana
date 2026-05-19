package services

import models._
import models.EstadoPedido._
import utils.Estadisticas

case class MetricaConductor(
  conductor: Conductor,
  totalPedidos: Int,
  entregasExitosas: Int,
  devoluciones: Int,
  retrasoPromedio: Double,
  eficiencia: Double
)

object ConductoresService {
  def metricas(conductores: List[Conductor], pedidos: List[Pedido]): List[MetricaConductor] = {
    val pedidosPorConductor = pedidos.flatMap(p => p.conductorId.map(_ -> p)).groupBy(_._1).map {
      case (id, pares) => id -> pares.map(_._2)
    }

    conductores.map { conductor =>
      val propios = pedidosPorConductor.getOrElse(conductor.id, Nil)
      val exitosos = propios.count(_.estado == Entregado)
      val devoluciones = propios.count(_.estado == Devuelto)
      val retrasos = propios.map(p => math.max(0, p.tiempoRealMin - p.tiempoEstimadoMin))
      val retrasoPromedio = Estadisticas.redondear(Estadisticas.promedioInt(retrasos))
      val puntualidad = propios.count(p => p.tiempoRealMin <= p.tiempoEstimadoMin)
      val eficiencia = Estadisticas.redondear(
        Estadisticas.porcentaje(exitosos.toDouble + (puntualidad.toDouble * 0.5), propios.size.toDouble * 1.5)
      )

      MetricaConductor(conductor, propios.size, exitosos, devoluciones, retrasoPromedio, eficiencia)
    }
  }

  def conductorMasEntregas(metricas: List[MetricaConductor]): Option[MetricaConductor] =
    metricas.sortBy(_.entregasExitosas).reverse.headOption

  def conductorMasDevoluciones(metricas: List[MetricaConductor]): Option[MetricaConductor] =
    metricas.sortBy(_.devoluciones).reverse.headOption

  def conductorMayorRetraso(metricas: List[MetricaConductor]): Option[MetricaConductor] =
    metricas.sortBy(_.retrasoPromedio).reverse.headOption

  def superioresAlPromedio(metricas: List[MetricaConductor]): List[MetricaConductor] = {
    val promedioGlobal = Estadisticas.promedio(metricas.map(_.eficiencia))
    metricas.filter(_.eficiencia > promedioGlobal).sortBy(_.eficiencia).reverse
  }
}
