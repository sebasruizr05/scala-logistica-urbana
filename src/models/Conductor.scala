package models

case class Conductor(
  id: String,
  nombre: String,
  licencia: String,
  vehiculosAutorizados: List[String]
)
