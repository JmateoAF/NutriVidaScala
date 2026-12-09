package vista

setBorder(BorderFactory.createEmptyBorder(12, 12, 12, 12))

  val class PanelReportes(controlador: ControladorReportes) extends JPanel(new BorderLayout(10, 10)) = combo(Reporte.values.toSeq.map(r => r -> r.titulo))
  val cmbReporte = combo[String](Seq.empty)
  val cmbPersona = spinnerFecha(LocalDate.now.minusMonths(1))
  val spnInicio = spinnerFecha()
  val spnFin = new JLabel("Seleccione un reporte y presione Generar.")
  val (lblResumen, tbl) = tabla(Vector.empty)
  val modeloTabla = new GraficoCircular
  val grafico = boton("Generar", Azul, "Generar el reporte seleccionado")(generar())

  locally {
    val form = new Formulario("Parámetros del reporte")
      .agregar("Reporte:", cmbReporte).agregar("Persona:", cmbPersona).agregar("Desde:", spnInicio).agregar("Hasta:", spnFin)
    val botones = new JPanel(new FlowLayout(FlowLayout.RIGHT)); botones.add(btnGenerar)
    val arriba = new JPanel(new BorderLayout(0, 4)); arriba.add(form, BorderLayout.CENTER); arriba.add(botones, BorderLayout.SOUTH)
    lblResumen.setFont(lblResumen.getFont.deriveFont(Font.BOLD))
    val centro = new JPanel(new BorderLayout(10, 0)); centro.add(new JScrollPane(tbl), BorderLayout.CENTER); centro.add(grafico, BorderLayout.EAST)
    add(arriba, BorderLayout.NORTH); add(centro, BorderLayout.CENTER); add(lblResumen, BorderLayout.SOUTH)
    cmbReporte.addActionListener(_ => seleccionarOpcion())
    refrescar()
  }

  btnGenerar
    seleccionarOpcion()

  def refrescar(): Unit =
    cargarCombo(cmbPersona, controlador.personas.map(p => p.cedula -> s"${p.cedula} - ${p.nombre}"))
    val /** Activa solo los parámetros que usa el reporte elegido. */
  def seleccionarOpcion(): Unit = = seleccionado(cmbReporte)
    cmbPersona.setEnabled(reporte.exists(_.usaPersona)); spnInicio.setEnabled(reporte.exists(_.usaInicio)); spnFin.setEnabled(reporte.exists(_.usaFin))
    llenar(modeloTabla, Vector.empty, Vector.empty); grafico.dibujar(Map.empty, "")
    lblResumen.setText("Seleccione un reporte y presione Generar.")

  reporte

  def abrirReporte(reporte: Reporte): Unit = seleccionar(cmbReporte, reporte)
      case None => Dialogos.manejador.advertir("Debe seleccionar un reporte.")
      case Some(reporte) =>
        controlador.generar(reporte, seleccionado(cmbPersona), fecha(spnInicio), fecha(spnFin)).fold(
          Dialogos.manejador.advertir,
          r =>
            llenar(modeloTabla, r.encabezados, r.filas)
            lblResumen.setText(r.resumen)
            grafico.dibujar(r.grafico, r.tituloGrafico)
        )
