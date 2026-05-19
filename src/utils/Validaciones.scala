package utils

import scala.util.Try
import models._

object Validaciones {
  type Resultado[A] = Either[List[String], A]

  private def noVacio(campo: String, valor: String): Option[String] =
    Option(valor).map(_.trim).filter(_.nonEmpty) match {
      case Some(_) => None
      case None    => Some(s"$campo vacio")
    }

  private def noNegativo(campo: String, valor: Double): Option[String] =
    Try(valor).toOption.filter(v => v >= 0 && !v.isNaN && !v.isInfinity) match {
      case Some(_) => None
      case None    => Some(s"$campo invalido")
    }

  private def noNegativoInt(campo: String, valor: Int): Option[String] =
    if (valor < 0) Some(s"$campo invalido") else None

  def validarCliente(cliente: Cliente): Resultado[Cliente] = {
    val errores = List(
      noVacio("id cliente", cliente.id),
      noVacio("nombre cliente", cliente.nombre),
      noVacio("zona cliente", cliente.zona),
      noNegativoInt("reclamaciones", cliente.reclamaciones)
    ).flatten

    if (errores.isEmpty) Right(cliente) else Left(errores)
  }

  def validarVehiculo(vehiculo: Vehiculo): Resultado[Vehiculo] = {
    val errores = List(
      noVacio("id vehiculo", vehiculo.id),
      noVacio("placa", vehiculo.placa),
      noNegativo("capacidad", vehiculo.capacidadKg),
      noNegativo("costo por km", vehiculo.costoPorKm)
    ).flatten

    if (errores.isEmpty) Right(vehiculo) else Left(errores)
  }

  def validarPedido(pedido: Pedido): Resultado[Pedido] = {
    val errores = List(
      noVacio("id pedido", pedido.id),
      noVacio("cliente", pedido.clienteId),
      noVacio("zona", pedido.zona),
      noNegativo("valor", pedido.valor),
      noNegativo("costo operativo", pedido.costoOperativo),
      noNegativo("distancia", pedido.distanciaKm),
      noNegativoInt("tiempo estimado", pedido.tiempoEstimadoMin),
      noNegativoInt("tiempo real", pedido.tiempoRealMin)
    ).flatten

    if (errores.isEmpty) Right(pedido) else Left(errores)
  }

  def limpiarDuplicadosClientes(clientes: List[Cliente]): List[Cliente] =
    clientes
      .filter(c => validarCliente(c).isRight)
      .groupBy(_.id)
      .values
      .toList
      .flatMap(_.headOption)

  def datosValidos[A](datos: List[A], validar: A => Resultado[A]): List[A] =
    datos.flatMap(dato => validar(dato) match {
      case Right(valor) => Some(valor)
      case Left(_)      => None
    })

  def errores[A](datos: List[A], validar: A => Resultado[A]): List[String] =
    datos.flatMap(dato => validar(dato) match {
      case Right(_)      => Nil
      case Left(errores) => errores
    })
}
