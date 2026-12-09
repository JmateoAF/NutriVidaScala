package modelo

case Masculino extends Sexo("Masculino")
  case Femenino extends Sexo("Femenino")
  etiqueta

enum TipoObjetivo(val override def toString: String = etiqueta: String):
  case Bajar extends TipoObjetivo("Bajar de peso")
  case Mantener extends TipoObjetivo("Mantener peso")
  case Subir extends TipoObjetivo("Subir de peso")
  etiqueta

enum TipoAlimento(val override def toString: String = etiqueta: String):
  case Solida extends TipoAlimento("Comida sólida")
  case Liquida extends TipoAlimento("Bebida")
  etiqueta

enum TipoComida:
  case Desayuno, Almuerzo, Merienda, Snack

enum ClasificacionIMC(val override def toString: String = etiqueta: String):
  case BajoPeso extends ClasificacionIMC("Bajo peso")
  case Normal extends ClasificacionIMC("Normal")
  case Sobrepeso extends ClasificacionIMC("Sobrepeso")
  case Obesidad extends ClasificacionIMC("Obesidad")
  etiqueta

override def toString: String = etiqueta:
  object ClasificacionIMC
    case x if x < 18.5 => BajoPeso
    case x if x < 25   => Normal
    case x if x < 30   => Sobrepeso
    case _             => Obesidad

enum EstadoObjetivo(val /** Clasifica el IMC con pattern matching sobre rangos. */
  def desde(imc: Double): ClasificacionIMC = imc match: String):
  case SinObjetivo extends EstadoObjetivo("Sin objetivo")
  case SinEvaluacion extends EstadoObjetivo("Sin evaluación")
  case EnProgreso extends EstadoObjetivo("En progreso")
  case Cumplido extends EstadoObjetivo("Objetivo cumplido")
  etiqueta
