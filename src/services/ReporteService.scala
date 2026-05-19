package services

import models._
import models.EstadoPedido._
import utils.{Estadisticas, JsonUtil, Validaciones}

case class DatosOperacion(
  conductores: List[Conductor],
  vehiculos: List[Vehiculo],
  clientes: List[Cliente],
  pedidos: List[Pedido]
)

object ReporteService {
  def generar(datos: DatosOperacion): String = {
    val clientesValidos = Validaciones.limpiarDuplicadosClientes(datos.clientes)
    val vehiculosValidos = Validaciones.datosValidos(datos.vehiculos, Validaciones.validarVehiculo)
    val pedidosValidos = Validaciones.datosValidos(datos.pedidos, Validaciones.validarPedido)

    val conductoresMetricas = ConductoresService.metricas(datos.conductores, pedidosValidos)
    val vehiculosMetricas = VehiculosService.metricas(vehiculosValidos, pedidosValidos)
    val clientesMetricas = ClientesService.metricas(clientesValidos, pedidosValidos)
    val zonasMetricas = ZonasService.metricasZonas(pedidosValidos)
    val rutasMetricas = ZonasService.metricasRutas(pedidosValidos)

    JsonUtil.objeto(List(
      "resumenEjecutivo" -> resumenEjecutivo(pedidosValidos, conductoresMetricas, vehiculosMetricas),
      "metricasGlobales" -> metricasGlobales(datos, clientesValidos, vehiculosValidos, pedidosValidos),
      "rankingConductores" -> rankingConductores(conductoresMetricas),
      "rankingVehiculos" -> rankingVehiculos(vehiculosMetricas),
      "estadisticasClientes" -> estadisticasClientes(clientesMetricas),
      "analisisGeografico" -> analisisGeografico(zonasMetricas, rutasMetricas),
      "alertasOperativas" -> alertasOperativas(pedidosValidos, conductoresMetricas, vehiculosMetricas, clientesMetricas, rutasMetricas),
      "erroresDatos" -> erroresDatos(datos)
    ))
  }

  private def resumenEjecutivo(
    pedidos: List[Pedido],
    conductores: List[MetricaConductor],
    vehiculos: List[MetricaVehiculo]
  ): String = {
    val entregados = pedidos.count(_.estado == Entregado)
    val cancelados = pedidos.count(_.estado == Cancelado)
    val eficienciaGlobal = Estadisticas.porcentaje(entregados.toDouble, pedidos.size.toDouble)
    val mejorConductor = ConductoresService.conductorMasEntregas(conductores).map(_.conductor.nombre).getOrElse("Sin datos")
    val vehiculosFuera = VehiculosService.fueraDeOperacion(vehiculos).size

    JsonUtil.objeto(List(
      "totalPedidos" -> JsonUtil.entero(pedidos.size),
      "entregados" -> JsonUtil.entero(entregados),
      "cancelados" -> JsonUtil.entero(cancelados),
      "eficienciaGlobal" -> JsonUtil.numero(eficienciaGlobal),
      "mejorConductor" -> JsonUtil.texto(mejorConductor),
      "vehiculosFueraOperacion" -> JsonUtil.entero(vehiculosFuera)
    ))
  }

  private def metricasGlobales(
    datosOriginales: DatosOperacion,
    clientesValidos: List[Cliente],
    vehiculosValidos: List[Vehiculo],
    pedidosValidos: List[Pedido]
  ): String = {
    val perdidas = pedidosValidos.filter(p => p.estado == Cancelado || p.estado == Devuelto).map(_.costoOperativo).sum
    val ingreso = pedidosValidos.filter(_.estado == Entregado).map(_.valor).sum
    val costo = pedidosValidos.map(_.costoOperativo).sum
    val retrasoPromedio = Estadisticas.promedioInt(pedidosValidos.map(p => math.max(0, p.tiempoRealMin - p.tiempoEstimadoMin)))
    val sinConductor = pedidosValidos.count(_.conductorId.isEmpty)

    JsonUtil.objeto(List(
      "clientesOriginales" -> JsonUtil.entero(datosOriginales.clientes.size),
      "clientesValidosSinDuplicar" -> JsonUtil.entero(clientesValidos.size),
      "vehiculosValidos" -> JsonUtil.entero(vehiculosValidos.size),
      "pedidosValidos" -> JsonUtil.entero(pedidosValidos.size),
      "pedidosSinConductor" -> JsonUtil.entero(sinConductor),
      "ingresos" -> JsonUtil.numero(ingreso),
      "costos" -> JsonUtil.numero(costo),
      "perdidasOperativas" -> JsonUtil.numero(perdidas),
      "utilidadEstimada" -> JsonUtil.numero(ingreso - costo),
      "retrasoPromedioMin" -> JsonUtil.numero(Estadisticas.redondear(retrasoPromedio))
    ))
  }

  private def rankingConductores(metricas: List[MetricaConductor]): String =
    JsonUtil.objeto(List(
      "masEntregas" -> conductorOpt(ConductoresService.conductorMasEntregas(metricas)),
      "masDevoluciones" -> conductorOpt(ConductoresService.conductorMasDevoluciones(metricas)),
      "mayorRetraso" -> conductorOpt(ConductoresService.conductorMayorRetraso(metricas)),
      "superioresPromedio" -> JsonUtil.arreglo(ConductoresService.superioresAlPromedio(metricas).map(conductorJson))
    ))

  private def rankingVehiculos(metricas: List[MetricaVehiculo]): String =
    JsonUtil.objeto(List(
      "mayorConsumo" -> JsonUtil.arreglo(VehiculosService.mayorConsumo(metricas).take(5).map(vehiculoJson)),
      "masFallas" -> JsonUtil.arreglo(VehiculosService.masFallas(metricas).take(5).map(vehiculoJson)),
      "masRentables" -> JsonUtil.arreglo(VehiculosService.masRentables(metricas).take(5).map(vehiculoJson)),
      "salirOperacion" -> JsonUtil.arreglo(VehiculosService.fueraDeOperacion(metricas).map(vehiculoJson))
    ))

  private def estadisticasClientes(metricas: List[MetricaCliente]): String =
    JsonUtil.objeto(List(
      "masCancelaciones" -> JsonUtil.arreglo(ClientesService.masCancelaciones(metricas).take(5).map(clienteJson)),
      "masReclamaciones" -> JsonUtil.arreglo(ClientesService.masReclamaciones(metricas).take(5).map(clienteJson)),
      "premium" -> JsonUtil.arreglo(ClientesService.premium(metricas).map(clienteJson)),
      "altoRiesgo" -> JsonUtil.arreglo(ClientesService.altoRiesgo(metricas).map(clienteJson))
    ))

  private def analisisGeografico(zonas: List[MetricaZona], rutas: List[MetricaRuta]): String =
    JsonUtil.objeto(List(
      "zonasMasLentas" -> JsonUtil.arreglo(ZonasService.zonasMasLentas(zonas).map(zonaJson)),
      "zonasMayorTrafico" -> JsonUtil.arreglo(ZonasService.zonasMayorTrafico(zonas).map(zonaJson)),
      "zonasMasRentables" -> JsonUtil.arreglo(ZonasService.zonasMasRentables(zonas).map(zonaJson)),
      "rutasPeligrosas" -> JsonUtil.arreglo(ZonasService.rutasPeligrosas(rutas).map(rutaJson))
    ))

  private def alertasOperativas(
    pedidos: List[Pedido],
    conductores: List[MetricaConductor],
    vehiculos: List[MetricaVehiculo],
    clientes: List[MetricaCliente],
    rutas: List[MetricaRuta]
  ): String = {
    val pedidosCanceladosAntesSalir = pedidos.filter(p => p.estado == Cancelado && p.tiempoRealMin == 0).map(_.id)
    val conductoresBajoRendimiento = conductores.filter(c => c.totalPedidos > 0 && c.eficiencia < 50).map(_.conductor.nombre)
    val vehiculosCriticos = vehiculos.filter(_.debeSalirOperacion).map(_.vehiculo.placa)
    val clientesRiesgo = clientes.filter(_.esAltoRiesgo).map(_.cliente.nombre)
    val rutasCriticas = rutas.filter(_.riesgo >= 3).map(_.ruta)

    JsonUtil.objeto(List(
      "pedidosCanceladosAntesDeSalir" -> JsonUtil.arreglo(pedidosCanceladosAntesSalir.map(JsonUtil.texto)),
      "conductoresBajoRendimiento" -> JsonUtil.arreglo(conductoresBajoRendimiento.map(JsonUtil.texto)),
      "vehiculosCriticos" -> JsonUtil.arreglo(vehiculosCriticos.map(JsonUtil.texto)),
      "clientesAltoRiesgo" -> JsonUtil.arreglo(clientesRiesgo.map(JsonUtil.texto)),
      "rutasCriticas" -> JsonUtil.arreglo(rutasCriticas.map(JsonUtil.texto))
    ))
  }

  private def erroresDatos(datos: DatosOperacion): String = {
    val erroresClientes = Validaciones.errores(datos.clientes, Validaciones.validarCliente)
    val erroresVehiculos = Validaciones.errores(datos.vehiculos, Validaciones.validarVehiculo)
    val erroresPedidos = Validaciones.errores(datos.pedidos, Validaciones.validarPedido)
    val clientesDuplicados = datos.clientes.groupBy(_.id).collect { case (id, xs) if id.trim.nonEmpty && xs.size > 1 => s"cliente duplicado: $id" }.toList

    JsonUtil.arreglo((erroresClientes ++ erroresVehiculos ++ erroresPedidos ++ clientesDuplicados).distinct.map(JsonUtil.texto))
  }

  private def conductorOpt(metrica: Option[MetricaConductor]): String =
    metrica.map(conductorJson).getOrElse(JsonUtil.objeto(Nil))

  private def conductorJson(m: MetricaConductor): String =
    JsonUtil.objeto(List(
      "id" -> JsonUtil.texto(m.conductor.id),
      "nombre" -> JsonUtil.texto(m.conductor.nombre),
      "totalPedidos" -> JsonUtil.entero(m.totalPedidos),
      "entregasExitosas" -> JsonUtil.entero(m.entregasExitosas),
      "devoluciones" -> JsonUtil.entero(m.devoluciones),
      "retrasoPromedio" -> JsonUtil.numero(m.retrasoPromedio),
      "eficiencia" -> JsonUtil.numero(m.eficiencia)
    ))

  private def vehiculoJson(m: MetricaVehiculo): String =
    JsonUtil.objeto(List(
      "id" -> JsonUtil.texto(m.vehiculo.id),
      "placa" -> JsonUtil.texto(m.vehiculo.placa),
      "totalPedidos" -> JsonUtil.entero(m.totalPedidos),
      "consumo" -> JsonUtil.numero(m.consumo),
      "fallas" -> JsonUtil.entero(m.fallas),
      "rentabilidad" -> JsonUtil.numero(m.rentabilidad),
      "debeSalirOperacion" -> JsonUtil.booleano(m.debeSalirOperacion)
    ))

  private def clienteJson(m: MetricaCliente): String =
    JsonUtil.objeto(List(
      "id" -> JsonUtil.texto(m.cliente.id),
      "nombre" -> JsonUtil.texto(m.cliente.nombre),
      "totalPedidos" -> JsonUtil.entero(m.totalPedidos),
      "cancelaciones" -> JsonUtil.entero(m.cancelaciones),
      "devoluciones" -> JsonUtil.entero(m.devoluciones),
      "reclamaciones" -> JsonUtil.entero(m.reclamaciones),
      "valorTotal" -> JsonUtil.numero(m.valorTotal),
      "altoRiesgo" -> JsonUtil.booleano(m.esAltoRiesgo)
    ))

  private def zonaJson(m: MetricaZona): String =
    JsonUtil.objeto(List(
      "zona" -> JsonUtil.texto(m.zona),
      "totalPedidos" -> JsonUtil.entero(m.totalPedidos),
      "retrasoPromedio" -> JsonUtil.numero(m.retrasoPromedio),
      "eventosTrafico" -> JsonUtil.entero(m.eventosTrafico),
      "rentabilidad" -> JsonUtil.numero(m.rentabilidad)
    ))

  private def rutaJson(m: MetricaRuta): String =
    JsonUtil.objeto(List(
      "ruta" -> JsonUtil.texto(m.ruta),
      "cancelaciones" -> JsonUtil.entero(m.cancelaciones),
      "devoluciones" -> JsonUtil.entero(m.devoluciones),
      "eventosTrafico" -> JsonUtil.entero(m.eventosTrafico),
      "riesgo" -> JsonUtil.entero(m.riesgo)
    ))
}
