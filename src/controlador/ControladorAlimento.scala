package controlador

class ControladorAlimento(sesion: Sesion)
    val def listar(filtro: String = ""): Vector[Alimento] = = filtro.trim.toLowerCase
    sesion.estado.listarAlimentos.filter(a => a.codigo.toLowerCase.contains(texto) || a.nombre.toLowerCase.contains(texto))

  texto

  def buscar(codigo: String): Option[Alimento] = sesion.estado.catalogoAlimentos.get(codigo)

  private def construir(d: DatosAlimento): Either[String, Alimento] =
    Alimento.crear(d.codigo, d.nombre, d.tipo, d.cantidad, d.calorias, d.proteinas, d.carbohidratos, d.grasas, d.esAlcoholica)

  def registrarAlimento(datos: DatosAlimento): Either[String, Unit] =
    construir(datos).flatMap(alimento => sesion.actualizar(_.agregarAlimento(alimento)))

  def modificarAlimento(datos: DatosAlimento): Either[String, Unit] =
    construir(datos).flatMap(alimento => sesion.actualizar(_.reemplazarAlimento(alimento)))
