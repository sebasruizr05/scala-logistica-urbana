package services

import models._
import models.EstadoPedido._
import models.TipoEvento._
import utils.Estadisticas

case class MetricaVehiculo(
  vehiculo: Vehiculo,
  totalPedidos: Int,
  consumo: Double,
  fallas: Int,
  ingresos: Double,
  costos: Double,
  rentabilidad: Double,
  debeSalirOperacion: Boolean
)

object VehiculosService {
  def metricas(vehiculos: List[Vehiculo], pedidos: List[Pedido]): List[MetricaVehiculo] = {
    val pedidosPorVehiculo = pedidos.flatMap(p => p.vehiculoId.map(_ -> p)).groupBy(_._1).map {
      case (id, pares) => id -> pares.map(_._2)
    }

    vehiculos.map { vehiculo =>
      val propios = pedidosPorVehiculo.getOrElse(vehiculo.id, Nil)
      val eventos = propios.flatMap(_.eventos)
      val consumoEventos = eventos.map(_.consumoCombustible).sum
      val consumoPorDistancia = propios.map(_.distanciaKm).sum * vehiculo.costoPorKm
      val consumo = Estadisticas.redondear(consumoEventos + consumoPorDistancia)
      val fallas = eventos.count(_.tipo == Falla)
      val ingresos = propios.filter(_.estado == Entregado).map(_.valor).sum
      val costos = propios.map(_.costoOperativo).sum + consumo + eventos.map(_.costo).sum
      val rentabilidad = Estadisticas.redondear(ingresos - costos)
      val sobreconsumo = propios.exists(_.distanciaKm > 0) && consumo / math.max(1.0, propios.map(_.distanciaKm).sum) > 3.5
      val debeSalir = !vehiculo.activo || fallas >= 2 || sobreconsumo || rentabilidad < 0

      MetricaVehiculo(vehiculo, propios.size, consumo, fallas, ingresos, Estadisticas.redondear(costos), rentabilidad, debeSalir)
    }
  }

  def mayorConsumo(metricas: List[MetricaVehiculo]): List[MetricaVehiculo] =
    metricas.sortBy(_.consumo).reverse

  def masFallas(metricas: List[MetricaVehiculo]): List[MetricaVehiculo] =
    metricas.sortBy(_.fallas).reverse

  def masRentables(metricas: List[MetricaVehiculo]): List[MetricaVehiculo] =
    metricas.sortBy(_.rentabilidad).reverse

  def fueraDeOperacion(metricas: List[MetricaVehiculo]): List[MetricaVehiculo] =
    metricas.filter(_.debeSalirOperacion).sortBy(_.rentabilidad)
}
