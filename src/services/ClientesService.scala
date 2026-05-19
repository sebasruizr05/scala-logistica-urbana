package services

import models._
import models.EstadoPedido._

case class MetricaCliente(
  cliente: Cliente,
  totalPedidos: Int,
  cancelaciones: Int,
  devoluciones: Int,
  reclamaciones: Int,
  valorTotal: Double,
  esAltoRiesgo: Boolean
)

object ClientesService {
  def metricas(clientes: List[Cliente], pedidos: List[Pedido]): List[MetricaCliente] = {
    val pedidosPorCliente = pedidos.groupBy(_.clienteId)

    clientes.map { cliente =>
      val propios = pedidosPorCliente.getOrElse(cliente.id, Nil)
      val cancelaciones = propios.count(_.estado == Cancelado)
      val devoluciones = propios.count(_.estado == Devuelto)
      val valorTotal = propios.filter(_.estado == Entregado).map(_.valor).sum
      val incidencias = propios.flatMap(_.incidencias).size
      val riesgo = cancelaciones + devoluciones + cliente.reclamaciones + incidencias

      MetricaCliente(cliente, propios.size, cancelaciones, devoluciones, cliente.reclamaciones, valorTotal, riesgo >= 4)
    }
  }

  def masCancelaciones(metricas: List[MetricaCliente]): List[MetricaCliente] =
    metricas.sortBy(_.cancelaciones).reverse

  def masReclamaciones(metricas: List[MetricaCliente]): List[MetricaCliente] =
    metricas.sortBy(_.reclamaciones).reverse

  def premium(metricas: List[MetricaCliente]): List[MetricaCliente] =
    metricas.filter(m => m.cliente.premium && !m.esAltoRiesgo).sortBy(_.valorTotal).reverse

  def altoRiesgo(metricas: List[MetricaCliente]): List[MetricaCliente] =
    metricas.filter(_.esAltoRiesgo).sortBy(m => m.cancelaciones + m.devoluciones + m.reclamaciones).reverse
}
