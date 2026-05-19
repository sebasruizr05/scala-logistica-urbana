package models

sealed trait EstadoPedido {
  def nombre: String
}

object EstadoPedido {
  case object EnRuta extends EstadoPedido { val nombre = "EN_RUTA" }
  case object Entregado extends EstadoPedido { val nombre = "ENTREGADO" }
  case object Devuelto extends EstadoPedido { val nombre = "DEVUELTO" }
  case object Cancelado extends EstadoPedido { val nombre = "CANCELADO" }
  case object Reprogramado extends EstadoPedido { val nombre = "REPROGRAMADO" }

  def desdeTexto(texto: String): Option[EstadoPedido] =
    Option(texto)
      .map(_.trim.toUpperCase)
      .flatMap {
        case "EN_RUTA"       => Some(EnRuta)
        case "ENTREGADO"     => Some(Entregado)
        case "DEVUELTO"      => Some(Devuelto)
        case "CANCELADO"     => Some(Cancelado)
        case "REPROGRAMADO"  => Some(Reprogramado)
        case _               => None
      }
}

case class Pedido(
  id: String,
  clienteId: String,
  conductorId: Option[String],
  vehiculoId: Option[String],
  origen: String,
  destino: String,
  zona: String,
  ruta: String,
  estado: EstadoPedido,
  valor: Double,
  costoOperativo: Double,
  distanciaKm: Double,
  tiempoEstimadoMin: Int,
  tiempoRealMin: Int,
  incidencias: List[String],
  eventos: List[Evento]
)
