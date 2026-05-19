package models

case class Cliente(
  id: String,
  nombre: String,
  zona: String,
  premium: Boolean,
  reclamaciones: Int
)
