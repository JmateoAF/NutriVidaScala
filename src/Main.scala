// REALIZADO POR: JOSTIN AUCANCELA Y JOSÉ TENESACA

import javax.swing.{SwingUtilities, UIManager}

import controlador.Sesion
import modelo.Repositorio
import vista.VentanaPrincipal

object Main {
  def main(args: Array[String]): Unit = {
    try UIManager.setLookAndFeel(UIManager.getSystemLookAndFeelClassName)
    catch case _: Exception => ()  // si no se puede aplicar el aspecto del sistema, se usa el predeterminado

      val sesion = new Sesion(new Repositorio())  // carga lo guardado en la ejecución anterior
      SwingUtilities.invokeLater(() => new VentanaPrincipal(sesion).setVisible(true))
}

