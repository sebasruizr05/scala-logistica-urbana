package services

import models._
import models.EstadoPedido._
import models.TipoEvento._
import utils.Estadisticas

case class MetricaZona(
  zona: String,
  totalPedidos: Int,
  retrasoPromedio: Double,
  eventosTrafico: Int,
  rentabilidad: Double
)

case class MetricaRuta(
  ruta: String,
  cancelaciones: Int,
  devoluciones: Int,
  eventosTrafico: Int,
  riesgo: Int
)

object ZonasService {
  def metricasZonas(pedidos: List[Pedido]): List[MetricaZona] =
    pedidos.groupBy(_.zona).toList.map {
      case (zona, propios) =>
        val retrasos = propios.map(p => math.max(0, p.tiempoRealMin - p.tiempoEstimadoMin))
        val trafico = propios.flatMap(_.eventos).count(_.tipo == Trafico)
        val rentabilidad = propios.filter(_.estado == Entregado).map(_.valor).sum - propios.map(_.costoOperativo).sum

        MetricaZona(zona, propios.size, Estadisticas.redondear(Estadisticas.promedioInt(retrasos)), trafico, Estadisticas.redondear(rentabilidad))
    }

  def metricasRutas(pedidos: List[Pedido]): List[MetricaRuta] =
    pedidos.groupBy(_.ruta).toList.map {
      case (ruta, propios) =>
        val cancelaciones = propios.count(_.estado == Cancelado)
        val devoluciones = propios.count(_.estado == Devuelto)
        val trafico = propios.flatMap(_.eventos).count(_.tipo == Trafico)
        val riesgo = (cancelaciones * 3) + (devoluciones * 2) + trafico

        MetricaRuta(ruta, cancelaciones, devoluciones, trafico, riesgo)
    }

  def zonasMasLentas(metricas: List[MetricaZona]): List[MetricaZona] =
    metricas.sortBy(_.retrasoPromedio).reverse

  def zonasMayorTrafico(metricas: List[MetricaZona]): List[MetricaZona] =
    metricas.sortBy(_.eventosTrafico).reverse

  def zonasMasRentables(metricas: List[MetricaZona]): List[MetricaZona] =
    metricas.sortBy(_.rentabilidad).reverse

  def rutasPeligrosas(metricas: List[MetricaRuta]): List[MetricaRuta] =
    metricas.filter(_.riesgo > 0).sortBy(_.riesgo).reverse
}
