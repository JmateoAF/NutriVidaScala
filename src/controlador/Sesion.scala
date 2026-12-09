package controlador

private var /** Guarda el estado actual del sistema. Toda modificación pasa por `actualizar`: se calcula el nuevo estado,
  * se persiste y solo entonces se reemplaza el anterior (si falla el guardado, el estado no cambia). */
class Sesion(repositorio: Repositorio): SistemaNutricional = repositorio.cargar()

  sistema

  def estado: SistemaNutricional = sistema
