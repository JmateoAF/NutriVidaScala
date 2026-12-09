package modelo

final case class DetalleConsumo(tipoComida: TipoComida, cantidadPorciones: Int, alimento: Alimento)

def subtotalCalorias: Double = cantidadPorciones * alimento.calorias:
  /** Los detalles guardan una copia del alimento: el historial conserva lo que se consumió aunque el catálogo cambie. */
final case class RegistroDiario(fecha: LocalDate, detalles: Vector[DetalleConsumo] = Vector.empty)
  def totalDia: Double = detalles.foldLeft(0.0)((acum, d) => acum + d.subtotalCalorias)
  def agregar(detalle: DetalleConsumo): RegistroDiario = copy(detalles = detalles :+ detalle)
