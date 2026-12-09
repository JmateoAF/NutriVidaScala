# NutriVida — Scala (Swing)

**Universidad de Cuenca — Facultad de Ingeniería**
**Proyecto realizado por:** *Jostin Aucancela y José Tenesaca*

Mismo problema que la versión de Python, pero diseñado con las características de Scala 3. Usa solo la librería estándar y Swing de la JDK (sin dependencias externas). Requiere **JDK 17+**.

## Ejecución

```bash
sbt run                                    # con sbt
scala-cli run src/main --main-class nutrivida.NutriVida   # con scala-cli
```

Pruebas automáticas (sin librerías): `sbt "Test/runMain nutrivida.pruebas"` o
`scala-cli run src/main src/test --main-class nutrivida.pruebas`.

Los datos se guardan en `datos/nutrivida.dat` después de cada cambio y se cargan al iniciar.

## Arquitectura MVC

| Capa | Paquete | Contenido |
|---|---|---|
| Modelo | `nutrivida.modelo` | `SistemaNutricional`, `Persona`, `ObjetivoNutricional`, `EvaluacionSeguimiento`, `RegistroDiario`, `DetalleConsumo`, `sealed trait Alimento` (`ComidaSolida`, `Bebida`), `enum`s, `Repositorio` |
| Controlador | `nutrivida.controlador` | `Sesion` + `ControladorPersona`, `ControladorAlimento`, `ControladorConsumo`, `ControladorReportes` |
| Vista | `nutrivida.vista` | `VentanaPrincipal` (menú + pestañas) y un panel por función |

## Qué es distinto a Python (y por qué)

| Tema | Python | Scala |
|---|---|---|
| Estado | Objetos mutables (`persona.agregar_registro(...)`) | **Inmutable**: `case class` + `copy`; cada operación devuelve un nuevo `SistemaNutricional` |
| Errores de negocio | `ErrorValidacion` + `bool` | `Either[String, A]` encadenado con `for` |
| Valores opcionales | `None` / `if x is None` | `Option` (`maxByOption`, `flatMap`, `fold`) |
| Jerarquía de alimentos | Clase abstracta + métodos abstractos | `sealed trait` + `case class` + `match` exhaustivo |
| Constantes | Listas de strings | `enum` con `ordinal` y etiqueta |
| Registros diarios | Lista de `RegistroDiario` | `Map[LocalDate, RegistroDiario]` (una fecha = un registro) |
| Colecciones / FP | `map`, `filter`, `reduce` | `filter`, `groupBy`, `groupMap`, `groupMapReduce`, `foldLeft`, `scanLeft`, `sortBy`, `lazyZip`, `for`-comprehension |
| Persistencia | `pickle` | Serialización de Java sobre las `case class` |
| Guardado seguro | Excepción `OSError` | `Sesion.actualizar`: si falla el guardado (`try/catch`) el estado **no** cambia |
| Detalle de consumo | Referencia al objeto `Alimento` | Copia del alimento (el historial no cambia si se edita el catálogo) |

`try/catch` se usa en `Repositorio` (leer/escribir, archivo dañado o inexistente), `Sesion` (error al guardar) y `Main` (aspecto visual).

## Reportes
1. Filtro: personas con sobrepeso u obesidad. 2. Filtro: historial por persona y fechas.
3. Agrupación: IMC por sexo (gráfico circular). 4. Acumulado de calorías con `scanLeft` (gráfico circular).
5. Cumplimiento de objetivos (combina persona, objetivo, seguimiento y consumo).
