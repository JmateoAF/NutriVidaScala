package controlador

import java.time.LocalDate
import nutrivida.modelo.*

// Datos "crudos" que la vista entrega al controlador (la validación ocurre en el modelo/controlador)
final case class DatosPersona(cedula: String, nombre: String, edad: Int, estatura: Double, sexo: Option[Sexo])
final case class DatosObjetivo(tipo: Option[TipoObjetivo], metaCalorica: Double, pesoDeseado: Double, fechaInicio: LocalDate)
final case class DatosSeguimiento(fecha: LocalDate, peso: Double, observaciones: String)
final case class DatosAlimento(codigo: String, nombre: String, tipo: Option[TipoAlimento], cantidad: Double, calorias: Double,
                               proteinas: Double, carbohidratos: Double, grasas: Double, esAlcoholica: Boolean)
