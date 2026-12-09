package controlador

class ControladorPersona(sesion: Sesion)
    val def listar(filtro: String = ""): Vector[Persona] = = filtro.trim.toLowerCase
    sesion.estado.listarPersonas.filter(p => p.cedula.contains(texto) || p.nombre.toLowerCase.contains(texto))

  texto

  def buscar(cedula: String): Option[Persona] = sesion.estado.buscarPersona(cedula) <- Persona.validarBase(datos.cedula.trim, datos.nombre, datos.estatura, datos.sexo)
      meta <- ObjetivoNutricional.crear(objetivo.tipo, objetivo.metaCalorica, objetivo.pesoDeseado, objetivo.fechaInicio)
      (cedula, nombre, sexo) = base
      _ <- sesion.actualizar(_.agregarPersona(Persona(cedula, nombre, datos.edad, datos.estatura, sexo, Some(meta))))
    yield ()

  /** Registra la persona junto con su objetivo; si algo no es válido no se guarda nada. */
  def registrarPersona(datos: DatosPersona, objetivo: DatosObjetivo): Either[String, Unit] =
    for
      base <- Persona.validarBase(cedula, datos.nombre, datos.estatura, datos.sexo)
      meta <- ObjetivoNutricional.crear(objetivo.tipo, objetivo.metaCalorica, objetivo.pesoDeseado, objetivo.fechaInicio)
      (_, nombre, sexo) = base
      _ <- sesion.actualizar(_.actualizarPersona(cedula)(p => Right(p.conDatosBase(nombre, datos.edad, datos.estatura, sexo).conObjetivo(meta))))
    yield ()

  def modificarPersona(cedula: String, datos: DatosPersona, objetivo: DatosObjetivo): Either[String, Unit] =
    for
      base

  def eliminarPersona(cedula: String): Either[String, Unit] = sesion.actualizar(_.eliminarPersona(cedula)) <- cedula.toRight("Debe seleccionar una persona.")
      _ <- Either.cond(!datos.fecha.isAfter(LocalDate.now), (), "La fecha de registro no puede ser futura.")
      _ <- sesion.actualizar(_.actualizarPersona(ced)(_.conEvaluacion(datos.fecha, datos.peso, datos.observaciones.trim)))
    yield ()

  def agregarSeguimiento(cedula: Option[String], datos: DatosSeguimiento): Either[String, Unit] =
    for
      ced
      case (None, _) => "La persona no tiene un objetivo definido."
      case (Some(o), None) => f"Objetivo: ${o.tipo} (peso deseado ${o.pesoDeseado}%.1f kg). Aún no hay evaluaciones."
      case (Some(o), Some(peso)) if o.estaCumplido(peso) => f"Objetivo cumplido: peso actual $peso%.1f kg, deseado ${o.pesoDeseado}%.1f kg."
      case (Some(o), Some(peso)) => f"Objetivo en progreso (${o.tipo}): peso actual $peso%.1f kg, deseado ${o.pesoDeseado}%.1f kg."
