package data

import models._
import models.EstadoPedido._
import models.TipoEvento._
import services.DatosOperacion

object DatosPrueba {
  val eventos: List[Evento] = List(
    Evento("E001", "P001", Some("V001"), "Medellin", Trafico, 12, 1.8, 9000, "Congestion avenida regional"),
    Evento("E002", "P002", Some("V002"), "Bello", Falla, 0, 0.0, 40000, "Falla electrica menor"),
    Evento("E003", "P003", Some("V003"), "Envigado", Combustible, 0, 8.2, 21000, "Consumo alto detectado"),
    Evento("E004", "P004", Some("V001"), "Itagui", Incidencia, 18, 1.5, 12000, "Direccion incompleta"),
    Evento("E005", "P005", Some("V004"), "Sabaneta", Trafico, 25, 2.4, 15000, "Accidente en ruta"),
    Evento("E006", "P006", Some("V002"), "Bello", Falla, 0, 0.0, 60000, "Freno revisado"),
    Evento("E007", "P007", Some("V003"), "Envigado", Combustible, 0, 9.1, 25000, "Consumo anormal"),
    Evento("E008", "P008", Some("V005"), "Medellin", GPS, 4, 0.8, 3000, "Desvio corto")
  )

  val conductores: List[Conductor] = List(
    Conductor("C001", "Ana Restrepo", "A2", List("V001", "V005")),
    Conductor("C002", "Luis Giraldo", "B1", List("V002")),
    Conductor("C003", "Marta Cano", "C1", List("V003", "V004")),
    Conductor("C004", "Jorge Marin", "B2", List("V001", "V002"))
  )

  val vehiculos: List[Vehiculo] = List(
    Vehiculo("V001", "KLM123", "Moto carga", 120, 1.2, activo = true),
    Vehiculo("V002", "TRK452", "Camioneta", 950, 2.1, activo = true),
    Vehiculo("V003", "EVN777", "Van", 700, 2.8, activo = true),
    Vehiculo("V004", "SBN888", "Camion", 2400, 3.6, activo = false),
    Vehiculo("V005", "MED909", "Moto", 80, 0.9, activo = true),
    Vehiculo("V006", "SIN000", "Van reserva", 600, 2.0, activo = true),
    Vehiculo("", "BAD999", "Dato corrupto", -10, 1.0, activo = true)
  )

  val clientes: List[Cliente] = List(
    Cliente("CL001", "Mercados Centro", "Medellin", premium = true, reclamaciones = 0),
    Cliente("CL002", "Farma Norte", "Bello", premium = false, reclamaciones = 3),
    Cliente("CL003", "Tecno Sur", "Envigado", premium = true, reclamaciones = 1),
    Cliente("CL004", "Tienda Industrial", "Itagui", premium = false, reclamaciones = 2),
    Cliente("CL005", "Mini Market Sabaneta", "Sabaneta", premium = false, reclamaciones = 4),
    Cliente("CL003", "Tecno Sur Duplicado", "Envigado", premium = true, reclamaciones = 1),
    Cliente("", "Cliente corrupto", "", premium = false, reclamaciones = -2)
  )

  val pedidos: List[Pedido] = List(
    Pedido("P001", "CL001", Some("C001"), Some("V001"), "Medellin", "Bello", "Medellin", "Medellin-Bello", Entregado, 95000, 42000, 18, 45, 57, Nil, eventosPorPedido("P001")),
    Pedido("P002", "CL002", Some("C002"), Some("V002"), "Bello", "Medellin", "Bello", "Bello-Medellin", Devuelto, 62000, 39000, 14, 35, 52, List("Cliente no disponible"), eventosPorPedido("P002")),
    Pedido("P003", "CL003", Some("C003"), Some("V003"), "Envigado", "Sabaneta", "Envigado", "Envigado-Sabaneta", Entregado, 130000, 65000, 11, 30, 29, Nil, eventosPorPedido("P003")),
    Pedido("P004", "CL004", Some("C001"), Some("V001"), "Itagui", "Medellin", "Itagui", "Itagui-Medellin", Reprogramado, 88000, 47000, 16, 40, 58, List("Direccion incompleta"), eventosPorPedido("P004")),
    Pedido("P005", "CL005", Some("C003"), Some("V004"), "Sabaneta", "Envigado", "Sabaneta", "Sabaneta-Envigado", Cancelado, 70000, 36000, 9, 25, 0, List("Cancelado antes de salir"), eventosPorPedido("P005")),
    Pedido("P006", "CL002", Some("C002"), Some("V002"), "Bello", "Copacabana", "Bello", "Bello-Copacabana", Cancelado, 54000, 51000, 13, 32, 20, List("Cambio solicitado"), eventosPorPedido("P006")),
    Pedido("P007", "CL003", Some("C003"), Some("V003"), "Envigado", "Medellin", "Envigado", "Envigado-Medellin", Entregado, 160000, 72000, 20, 55, 64, Nil, eventosPorPedido("P007")),
    Pedido("P008", "CL001", Some("C004"), Some("V005"), "Medellin", "Itagui", "Medellin", "Medellin-Itagui", Entregado, 78000, 35000, 12, 34, 38, Nil, eventosPorPedido("P008")),
    Pedido("P009", "CL005", None, Some("V006"), "Sabaneta", "Medellin", "Sabaneta", "Sabaneta-Medellin", EnRuta, 67000, 33000, 17, 48, 61, List("Sin conductor asignado"), Nil),
    Pedido("P010", "CL004", Some("C004"), None, "Itagui", "Bello", "Itagui", "Itagui-Bello", Cancelado, -5000, 20000, 19, 50, 0, List("Precio negativo corrupto"), Nil)
  )

  val operacion: DatosOperacion =
    DatosOperacion(conductores, vehiculos, clientes, pedidos)

  private def eventosPorPedido(idPedido: String): List[Evento] =
    eventos.filter(_.pedidoId == idPedido)
}
