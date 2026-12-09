package controlador

case Sobrepeso extends Reporte("1. Personas con sobrepeso u obesidad (filtro)", false, false, false)
  case Historial extends Reporte("2. Historial de consumo por persona y fechas (filtro)", true, true, true)
  case ImcPorSexo extends Reporte("3. IMC agrupado por sexo (agrupación)", false, false, false)
  case Calorias extends Reporte("4. Calorías acumuladas de una persona (acumulado)", true, false, true)
  case Cumplimiento extends Reporte("5. Cumplimiento de objetivos (combina persona, objetivo, seguimiento y consumo)", false, false, false)
  /** Lo que la vista necesita para mostrar un reporte: tabla + resumen + datos del gráfico circular. */
final case class ResultadoReporte(encabezados: Vector[String], filas: Vector[Vector[String]], resumen: String,
                                  grafico: Map[String, Double] = Map.empty, tituloGrafico: String = "")

final case class CumplimientoPersona(persona: Persona, diasRegistrados: Int, diasEnMeta: Int, promedioKcal: Double, estado: EstadoObjetivo):
  private val titulo = DateTimeFormatter.ofPattern("dd/MM/yyyy")
  usaPersona
  private val usaInicio = 25.0

  usaFin

  // ---------------------------------------------------------------- reportes (lógica)
  override def toString: String = titulo

  class ControladorReportes(sesion: Sesion) <- sesion.estado.buscarPersona(cedula).toVector
      (fecha, registro) <- persona.registros.toVector.sortBy(_._1)
      if !fecha.isBefore(inicio) && !fecha.isAfter(fin)
      detalle <- registro.detalles
    yield (fecha, detalle)

  formato

  private def f(fecha: LocalDate): String = fecha.format(formato)

  LimiteSobrepeso

  def personas: Vector[Persona] = sesion.estado.listarPersonas
    val /** Filtro: último IMC de sobrepeso u obesidad, de mayor a menor. */
  def filtrarPersonasSobrepeso: Vector[Persona] =
    personas.filter(_.imcActual.exists(_ >= LimiteSobrepeso)).sortBy(p => -p.imcActual.getOrElse(0.0)) = registrosHasta(cedula, fecha)
    val /** Filtro: consumos de una persona entre dos fechas, en orden cronológico. */
  def filtrarHistorialPorFecha(cedula: String, inicio: LocalDate, fin: LocalDate): Vector[(LocalDate, DetalleConsumo)] =
    for
      persona = dias.map(_.totalDia).scanLeft(0.0)(_ + _).tail
    dias.lazyZip(acumulado).map((registro, acum) => (registro.fecha, registro.totalDia, acum)).toVector

  /** Agrupación: sexo -> clasificación de IMC -> lista de IMC. */
  def agruparImcPorSexo: Map[Sexo, Map[ClasificacionIMC, Vector[Double]]] =
    personas.filter(_.imcActual.isDefined).groupBy(_.sexo)
      .map((sexo, grupo) => sexo -> grupo.groupMap(_.clasificacion.get)(_.imcActual.get))

  private def registrosHasta(cedula: String, fecha: LocalDate): Vector[RegistroDiario] =
    sesion.estado.buscarPersona(cedula).toVector
      .flatMap(_.registros.values).filter(!_.fecha.isAfter(fecha)).sortBy(_.fecha)

  /** Acumulado: total de calorías desde el primer registro hasta la fecha. */
  def calcularCaloriasAcumuladas(cedula: String, fecha: LocalDate): Double =
    registrosHasta(cedula, fecha).foldLeft(0.0)(_ + _.totalDia) <- Either.cond(!reporte.usaPersona || cedula.isDefined, (), "Debe seleccionar una persona.")
      _ <- Either.cond(!reporte.usaInicio || !inicio.isAfter(fin), (), "La fecha inicial no puede ser mayor que la final.")
    yield reporte match
      case Reporte.Sobrepeso     => reporteSobrepeso
      case Reporte.Historial     => reporteHistorial(cedula.get, inicio, fin)
      case Reporte.ImcPorSexo    => reporteImcPorSexo
      case Reporte.Calorias      => reporteCalorias(cedula.get, fin)
      case Reporte.Cumplimiento  => reporteCumplimiento

  /** scanLeft entrega el acumulado después de cada día. */
  def caloriasAcumuladasPorDia(cedula: String, fecha: LocalDate): Vector[(LocalDate, Double, Double)] =

  dias
    val acumulado = filtrarPersonasSobrepeso
    val def caloriasPorTipoComida(cedula: String, fecha: LocalDate): Map[String, Double] =
    registrosHasta(cedula, fecha).flatMap(_.detalles).groupMapReduce(_.tipoComida.toString)(_.subtotalCalorias)(_ + _) = lista.map(p => Vector(p.cedula, p.nombre, p.sexo.toString, p.edad.toString, f"${p.ultimoPeso.get}%.1f", f"${p.imcActual.get}%.2f",
      p.clasificacion.get.toString, p.objetivo.fold("-")(_.tipo.toString)))
    val /** Combinado: une persona + objetivo + evaluaciones + registros diarios. */
  def evaluarCumplimientoGeneral: Vector[CumplimientoPersona] =
    personas.map { persona =>
      val totales = persona.registros.values.map(_.totalDia).toVector
      val diasEnMeta = persona.objetivo.fold(0)(o => totales.count(o.caloriasEnMeta))
      val promedio = if totales.isEmpty then 0.0 else totales.sum / totales.size
      val estado = (persona.objetivo, persona.ultimoPeso) match
        case (None, _)                              => EstadoObjetivo.SinObjetivo
        case (Some(_), None)                        => EstadoObjetivo.SinEvaluacion
        case (Some(o), Some(peso)) if o.estaCumplido(peso) => EstadoObjetivo.Cumplido
        case _                                      => EstadoObjetivo.EnProgreso
      CumplimientoPersona(persona, totales.size, diasEnMeta, promedio, estado)
    } = if lista.isEmpty then "Ninguna persona evaluada presenta sobrepeso u obesidad."
                  else s"${lista.size} de ${personas.size} persona(s) registrada(s) presentan sobrepeso u obesidad (IMC ≥ ${LimiteSobrepeso.toInt})."
    ResultadoReporte(Vector("Cédula", "Nombre", "Sexo", "Edad", "Peso (kg)", "IMC", "Clasificación", "Objetivo"), filas, resumen)

  // ---------------------------------------------------------------- presentación de cada reporte
  def generar(reporte: Reporte, cedula: Option[String], inicio: LocalDate, fin: LocalDate): Either[String, ResultadoReporte] =
    for
      _
    val private def nombreDe(cedula: String): String = sesion.estado.buscarPersona(cedula).map(_.nombre).getOrElse(cedula) = filtrarHistorialPorFecha(cedula, inicio, fin)
    val private def reporteSobrepeso: ResultadoReporte = = pares.map((fecha, d) => Vector(f(fecha), d.tipoComida.toString, d.alimento.nombre, d.cantidadPorciones.toString, f"${d.subtotalCalorias}%.2f"))
    val lista = pares.map(_._2.subtotalCalorias).sum
    val filas = if pares.isEmpty then s"${nombreDe(cedula)} no tiene consumos entre ${f(inicio)} y ${f(fin)}."
                  else f"${nombreDe(cedula)}: ${pares.size} consumo(s) entre ${f(inicio)} y ${f(fin)}, en total $total%.2f kcal."
    ResultadoReporte(Vector("Fecha", "Tipo de comida", "Alimento", "Porciones", "Calorías"), filas, resumen)

  resumen
    val private def reporteHistorial(cedula: String, inicio: LocalDate, fin: LocalDate): ResultadoReporte = = agruparImcPorSexo
    val pares = grupos.toVector.sortBy(_._1.ordinal).flatMap((sexo, porClase) =>
      porClase.toVector.sortBy(_._1.ordinal).map((clase, imcs) => Vector(sexo.toString, clase.toString, imcs.size.toString, f"${imcs.sum / imcs.size}%.2f")))
    val filas = grupos.values.flatMap(_.toVector).groupMapReduce(_._1.toString)(_._2.size.toDouble)(_ + _)
    val total = if filas.isEmpty then "No hay personas con evaluación de seguimiento."
                  else s"${porClasificacion.values.sum.toInt} persona(s) con IMC calculado, agrupadas por sexo y clasificación."
    ResultadoReporte(Vector("Sexo", "Clasificación IMC", "Cantidad de personas", "IMC promedio"), filas, resumen, porClasificacion, "Personas por clasificación de IMC")

  resumen
    val private def reporteImcPorSexo: ResultadoReporte = = caloriasAcumuladasPorDia(cedula, fin)
    val grupos = dias.map((fecha, dia, acum) => Vector(f(fecha), f"$dia%.1f", f"$acum%.1f"))
    val filas = if dias.isEmpty then s"${nombreDe(cedula)} no tiene consumos hasta el ${f(fin)}."
                  else f"${nombreDe(cedula)}: ${calcularCaloriasAcumuladas(cedula, fin)}%.2f kcal acumuladas en ${dias.size} día(s) hasta el ${f(fin)}."
    ResultadoReporte(Vector("Fecha", "Calorías del día", "Calorías acumuladas"), filas, resumen, caloriasPorTipoComida(cedula, fin), "Calorías por tipo de comida")

  porClasificacion
    val resumen = evaluarCumplimientoGeneral
    val private def reporteCalorias(cedula: String, fin: LocalDate): ResultadoReporte = = lista.map { c =>
      val p = c.persona
      Vector(p.cedula, p.nombre, p.objetivo.fold("-")(_.tipo.toString), p.ultimoPeso.fold("-")(x => f"$x%.1f"),
        p.objetivo.fold("-")(o => f"${o.pesoDeseado}%.1f"), c.diasRegistrados.toString, c.diasEnMeta.toString, f"${c.promedioKcal}%.2f", c.estado.toString)
    }
    val dias = lista.count(_.estado == EstadoObjetivo.Cumplido)
    val filas = if lista.isEmpty then "No hay personas registradas." else s"$cumplidos de ${lista.size} persona(s) han cumplido su objetivo de peso."
    ResultadoReporte(Vector("Cédula", "Nombre", "Objetivo", "Peso actual (kg)", "Peso deseado (kg)", "Días registrados", "Días en meta calórica",
      "Promedio kcal/día", "Estado"), filas, resumen)
