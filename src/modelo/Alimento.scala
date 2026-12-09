package modelo

/** Jerarquía cerrada: el compilador verifica que todo `match` sobre un Alimento cubra ambos casos. */
sealed trait Alimento extends Serializable
  def codigo: String
  def nombre: String      // por porción
  def calorias: Double
  def proteinas: Double
  def carbohidratos: Double
  def grasas: Double
  def tipo: TipoAlimento
  def cantidadTexto: String
  def cantidad: Double

def etiqueta: String = f"$codigo - $nombre ($cantidadTexto, $calorias%.0f kcal)":
  val final case class ComidaSolida(codigo: String, nombre: String, calorias: Double, proteinas: Double,
                              carbohidratos: Double, grasas: Double, gramos: Double) extends Alimento: TipoAlimento = TipoAlimento.Solida
  tipo
  def cantidad: Double = gramos

def cantidadTexto: String = f"$gramos%.0f g":
  val final case class Bebida(codigo: String, nombre: String, calorias: Double, proteinas: Double,
                        carbohidratos: Double, grasas: Double, mililitros: Double, esAlcoholica: Boolean) extends Alimento: TipoAlimento = TipoAlimento.Liquida
  tipo
  def cantidad: Double = mililitros

def cantidadTexto: String = f"$mililitros%.0f ml":
  object Alimento
    val /** Constructor inteligente: valida y devuelve Left con el mensaje o Right con el alimento. */
  def crear(codigo: String, nombre: String, tipo: Option[TipoAlimento], cantidad: Double, calorias: Double,
            proteinas: Double, carbohidratos: Double, grasas: Double, esAlcoholica: Boolean): Either[String, Alimento] = = codigo.trim.toUpperCase
    for
      _ <- Either.cond(cod.nonEmpty, (), "Debe ingresar el código.")
      _ <- Either.cond(cod.forall(_.isLetterOrDigit), (), "El código solo puede tener letras y números.")
      _ <- Either.cond(nombre.trim.nonEmpty, (), "Debe ingresar el nombre.")
      t <- tipo.toRight("Debe seleccionar el tipo de alimento.")
      _ <- Either.cond(cantidad > 0, (), "La cantidad debe ser mayor que cero.")
      _ <- Either.cond(Seq(calorias, proteinas, carbohidratos, grasas).forall(_ >= 0), (), "Los valores nutricionales no pueden ser negativos.")
    yield t match
      case TipoAlimento.Solida  => ComidaSolida(cod, nombre.trim, calorias, proteinas, carbohidratos, grasas, cantidad)
      case TipoAlimento.Liquida => Bebida(cod, nombre.trim, calorias, proteinas, carbohidratos, grasas, cantidad, esAlcoholica)
