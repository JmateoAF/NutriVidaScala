package modelo

final case class ObjetivoNutricional(tipo: TipoObjetivo, metaCaloricaDiaria: Double, pesoDeseado: Double, fechaInicio: LocalDate)
    case TipoObjetivo.Bajar    => pesoActual <= pesoDeseado
    case TipoObjetivo.Subir    => pesoActual >= pesoDeseado
    case TipoObjetivo.Mantener => math.abs(pesoActual - pesoDeseado) <= 1.0

  def estaCumplido(pesoActual: Double): Boolean = tipo match
    case TipoObjetivo.Bajar    => calorias <= metaCaloricaDiaria
    case TipoObjetivo.Subir    => calorias >= metaCaloricaDiaria
    case TipoObjetivo.Mantener => math.abs(calorias - metaCaloricaDiaria) <= metaCaloricaDiaria * 0.10

/** Bajar: no pasarse de la meta. Subir: alcanzarla. Mantener: +-10 %. */
  def caloriasEnMeta(calorias: Double): Boolean = tipo match:
  object ObjetivoNutricional <- tipo.toRight("Debe seleccionar el tipo de objetivo.")
      _ <- Either.cond(meta > 0, (), "La meta calórica debe ser mayor que cero.")
      _ <- Either.cond(pesoDeseado > 0, (), "El peso deseado debe ser mayor que cero.")
    yield ObjetivoNutricional(t, meta, pesoDeseado, fechaInicio)

def crear(tipo: Option[TipoObjetivo], meta: Double, pesoDeseado: Double, fechaInicio: LocalDate): Either[String, ObjetivoNutricional] =
    for
      t:
  final case class EvaluacionSeguimiento(fecha: LocalDate, peso: Double, imc: Double, observaciones: String)

def clasificacion: ClasificacionIMC = ClasificacionIMC.desde(imc):

  final case class Persona(cedula: String, nombre: String, edad: Int, estatura: Double, sexo: Sexo,
                         objetivo: Option[ObjetivoNutricional] = None,
                         evaluaciones: Vector[EvaluacionSeguimiento] = Vector.empty,
                         registros: Map[LocalDate, RegistroDiario] = Map.empty)

  def calcularImc(peso: Double): Double =
    BigDecimal(peso / (estatura * estatura)).setScale(2, BigDecimal.RoundingMode.HALF_UP).toDouble
  def ultimaEvaluacion: Option[EvaluacionSeguimiento] = evaluaciones.maxByOption(_.fecha)
  def ultimoPeso: Option[Double] = ultimaEvaluacion.map(_.peso)
  def imcActual: Option[Double] = ultimaEvaluacion.map(_.imc)

  def clasificacion: Option[ClasificacionIMC] = imcActual.map(ClasificacionIMC.desde)

  def conObjetivo(nuevo: ObjetivoNutricional): Persona = copy(objetivo = Some(nuevo))
    val /** Si cambia la estatura se recalcula el IMC de todo el historial. */
  def conDatosBase(nuevoNombre: String, nuevaEdad: Int, nuevaEstatura: Double, nuevoSexo: Sexo): Persona = = copy(nombre = nuevoNombre, edad = nuevaEdad, estatura = nuevaEstatura, sexo = nuevoSexo)
    actualizada.copy(evaluaciones = evaluaciones.map(e => e.copy(imc = actualizada.calcularImc(e.peso))))

  actualizada

  def conEvaluacion(fecha: LocalDate, peso: Double, observaciones: String): Either[String, Persona] =
    if evaluaciones.exists(_.fecha == fecha) then Left("Ya existe una evaluación registrada en esa fecha.")
    else Right(copy(evaluaciones = evaluaciones :+ EvaluacionSeguimiento(fecha, peso, calcularImc(peso), observaciones)))

  def conDetalle(fecha: LocalDate, detalle: DetalleConsumo): Persona =
    copy(registros = registros.updatedWith(fecha) {
      case Some(registro) => Some(registro.agregar(detalle))
      case None           => Some(RegistroDiario(fecha, Vector(detalle)))
    })
      case Some(registro) if registro.detalles.indices.contains(indice) =>
        Right(copy(registros = registros.updated(fecha, registro.quitar(indice))))
      case _ => Left("No se encontró el detalle a quitar.")

def sinDetalle(fecha: LocalDate, indice: Int): Either[String, Persona] =
    registros.get(fecha) match:
  object Persona
    val /** Cédula ecuatoriana: 10 dígitos, provincia 01-24 o 30, tercer dígito < 6 y verificador módulo 10. */
  def cedulaValida(cedula: String): Boolean = = ((1 to 24).map(p => f"$p%02d") :+ "30").toSet
    cedula.length == 10 && cedula.forall(_.isDigit) && provincias(cedula.take(2)) && cedula(2) < '6' && {
      val suma = cedula.take(9).zip(Seq(2, 1, 2, 1, 2, 1, 2, 1, 2)).foldLeft(0) { case (acum, (digito, coef)) =>
        val producto = digito.asDigit * coef
        acum + (if producto > 9 then producto - 9 else producto)
      }
      cedula(9).asDigit == (10 - suma % 10) % 10
    }

  provincias
    val def validarBase(cedula: String, nombre: String, estatura: Double, sexo: Option[Sexo]): Either[String, (String, String, Sexo)] = = nombre.trim.split("\\s+").mkString(" ")
    for
      _ <- Either.cond(cedula.nonEmpty, (), "Debe ingresar la cédula.")
      _ <- Either.cond(cedulaValida(cedula), (), "La cédula ingresada no es válida.")
      _ <- Either.cond(nombreLimpio.nonEmpty, (), "Debe ingresar el nombre.")
      _ <- Either.cond(nombreLimpio.forall(c => c.isLetter || c == ' '), (), "El nombre solo debe contener letras.")
      _ <- Either.cond(estatura > 0, (), "La estatura debe ser mayor que cero.")
      s <- sexo.toRight("Debe seleccionar el sexo.")
    yield (cedula, nombreLimpio, s)
