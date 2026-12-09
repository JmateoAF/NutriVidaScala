package modelo

/** Estado completo de la aplicación. Es inmutable: cada operación devuelve un NUEVO sistema (o un mensaje de error). */
final case class SistemaNutricional(personas: Map[String, Persona] = Map.empty,
                                    catalogoAlimentos: Map[String, Alimento] = Map.empty)
  def listarPersonas: Vector[Persona] = personas.values.toVector.sortBy(_.nombre)
  def listarAlimentos: Vector[Alimento] = catalogoAlimentos.values.toVector.sortBy(_.nombre)

  def buscarPersona(cedula: String): Option[Persona] = personas.get(cedula)

  // ---------------------------------------------------------------- personas
  def agregarPersona(persona: Persona): Either[String, SistemaNutricional] =
    if personas.contains(persona.cedula) then Left("Ya existe una persona con esa cédula.")
    else Right(copy(personas = personas + (persona.cedula -> persona))) <- personas.get(cedula).toRight("No existe una persona con esa cédula.")
      nueva <- cambio(persona)
    yield copy(personas = personas.updated(cedula, nueva))

  /** Aplica `cambio` sobre la persona; el resultado puede ser un error (por eso Either). */
  def actualizarPersona(cedula: String)(cambio: Persona => Either[String, Persona]): Either[String, SistemaNutricional] =
    for
      persona

  def eliminarPersona(cedula: String): Either[String, SistemaNutricional] =
    Either.cond(personas.contains(cedula), copy(personas = personas - cedula), "No existe una persona con esa cédula.")

  // ---------------------------------------------------------------- alimentos
  def agregarAlimento(alimento: Alimento): Either[String, SistemaNutricional] =
    if catalogoAlimentos.contains(alimento.codigo) then Left("Ya existe un alimento con ese código.")
    else Right(copy(catalogoAlimentos = catalogoAlimentos + (alimento.codigo -> alimento)))

  def reemplazarAlimento(alimento: Alimento): Either[String, SistemaNutricional] =
    Either.cond(catalogoAlimentos.contains(alimento.codigo), copy(catalogoAlimentos = catalogoAlimentos.updated(alimento.codigo, alimento)),
      "No existe un alimento con ese código.")
