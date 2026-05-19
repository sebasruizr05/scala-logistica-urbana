package models

sealed trait TipoEvento {
  def nombre: String
}

object TipoEvento {
  case object GPS extends TipoEvento { val nombre = "GPS" }
  case object Trafico extends TipoEvento { val nombre = "TRAFICO" }
  case object Falla extends TipoEvento { val nombre = "FALLA" }
  case object Combustible extends TipoEvento { val nombre = "COMBUSTIBLE" }
  case object Incidencia extends TipoEvento { val nombre = "INCIDENCIA" }

  def desdeTexto(texto: String): Option[TipoEvento] =
    Option(texto)
      .map(_.trim.toUpperCase)
      .flatMap {
        case "GPS"          => Some(GPS)
        case "TRAFICO"      => Some(Trafico)
        case "FALLA"        => Some(Falla)
        case "COMBUSTIBLE"  => Some(Combustible)
        case "INCIDENCIA"   => Some(Incidencia)
        case _              => None
      }
}

case class Evento(
  id: String,
  pedidoId: String,
  vehiculoId: Option[String],
  zona: String,
  tipo: TipoEvento,
  minutosRetraso: Int,
  consumoCombustible: Double,
  costo: Double,
  descripcion: String
)
