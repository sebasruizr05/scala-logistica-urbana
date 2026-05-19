package models

case class Vehiculo(
  id: String,
  placa: String,
  tipo: String,
  capacidadKg: Double,
  costoPorKm: Double,
  activo: Boolean
)
