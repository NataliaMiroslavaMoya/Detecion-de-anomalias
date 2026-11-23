# =====================================================================
# Dashboard: Anomalías en el mercado laboral de Bolivia
# Lee "resultados_anomalias.csv" (lo genera R/02_deteccion_anomalias.R).
#
# Cómo abrirlo: en RStudio abrir este archivo y presionar "Run App",
# o desde la carpeta del proyecto ejecutar:  shiny::runApp("dashboard")
# =====================================================================

paquetes <- c("shiny", "bslib", "readr", "dplyr", "ggplot2", "plotly", "DT", "scales")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
invisible(lapply(paquetes, library, character.only = TRUE))

# ---- Colores (bandera de Bolivia) ---------------------------------
rojo <- "#D52B1E"; amarillo <- "#F2B705"; verde <- "#007934"; gris <- "#C9D1D9"

# ---- Datos --------------------------------------------------------
datos <- read_csv("resultados_anomalias.csv", show_col_types = FALSE)
datos$depto_nombre <- factor(datos$depto_nombre, levels = sort(unique(datos$depto_nombre)))

# z-scores para saber en qué rasgo se aleja más cada persona
Z <- scale(cbind(edad = datos$edad, aestudio = datos$aestudio,
                 log_ylab = log(datos$ylab), tothrs = datos$tothrs))
dominante <- apply(abs(Z), 1, which.max)
signo     <- Z[cbind(seq_len(nrow(Z)), dominante)] > 0
etiquetas_rasgo <- matrix(c("Edad muy baja", "Edad muy alta",
                            "Pocos años de estudio", "Muchos años de estudio",
                            "Ingreso muy bajo", "Ingreso muy alto",
                            "Jornada muy corta", "Jornada excesiva"),
                          ncol = 2, byrow = TRUE)
datos$rasgo_dom <- etiquetas_rasgo[cbind(dominante, ifelse(signo, 2, 1))]

metodos <- c("Consenso (2 o más métodos)", "Cualquier método", "GMM", "LOF", "Mahalanobis robusta (MCD)")
variables <- c("Edad (años)" = "edad", "Años de estudio" = "aestudio",
               "Ingreso laboral (Bs/mes)" = "ylab", "Horas por semana" = "tothrs",
               "Ingreso por hora (Bs)" = "ingreso_hora")

tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())

# ---- Interfaz -----------------------------------------------------
ui <- page_navbar(
  title = "Anomalías laborales en Bolivia",
  theme = bs_theme(version = 5, primary = verde, "navbar-bg" = verde),
  fillable = FALSE,

  sidebar = sidebar(
    width = 300,
    h5("Filtros"),
    selectInput("metodo", "¿Qué consideramos anomalía?", choices = metodos),
    sliderInput("contaminacion", "% de personas más atípicas por método",
                min = 1, max = 10, value = 3, step = 0.5, post = "%"),
    checkboxGroupInput("depto", "Departamento", choices = levels(datos$depto_nombre),
                       selected = levels(datos$depto_nombre)),
    checkboxGroupInput("area", "Área", choices = c("Urbana", "Rural"), selected = c("Urbana", "Rural"), inline = TRUE),
    checkboxGroupInput("sexo", "Sexo", choices = c("Hombre", "Mujer"), selected = c("Hombre", "Mujer"), inline = TRUE),
    helpText("Los puntajes de los métodos ya están calculados; el control de arriba solo mueve el corte.")
  ),

  nav_panel("Resumen",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Personas analizadas", textOutput("kpi_n"), theme = "primary"),
      value_box("Anomalías detectadas", textOutput("kpi_anom"), theme = "danger"),
      value_box("Porcentaje del total", textOutput("kpi_pct"), theme = "warning"),
      value_box("Ingreso mediano (anómalas / normales)", textOutput("kpi_ing"), theme = "secondary")
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("% de anomalías por departamento"), plotOutput("g_depto", height = 360)),
      card(card_header("¿Por qué son anómalas?"), plotOutput("g_rasgo", height = 360))
    )
  ),

  nav_panel("Explorador",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      selectInput("vx", "Eje X", choices = variables, selected = "tothrs"),
      selectInput("vy", "Eje Y", choices = variables, selected = "ylab"),
      checkboxInput("logy", "Escala logarítmica en Y", value = TRUE),
      helpText("Se muestra una muestra de las personas normales para que el gráfico sea fluido; todas las anomalías aparecen.")
    ),
    card(card_header("Personas normales vs. anomalías"), plotlyOutput("g_scatter", height = 520))
  ),

  nav_panel("Métodos",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Personas marcadas por cada método"), plotOutput("g_metodos", height = 340)),
      card(card_header("¿Cuántos métodos coinciden?"), plotOutput("g_coinc", height = 340))
    ),
    card(card_header("Cómo funciona cada método"),
      tags$ul(
        tags$li(tags$b("GMM:"), " ajusta una mezcla de distribuciones normales; marca a quien tiene muy baja probabilidad bajo ese modelo."),
        tags$li(tags$b("LOF:"), " compara la densidad local de cada persona con la de sus 30 vecinos más cercanos; marca a las que están más aisladas que su entorno."),
        tags$li(tags$b("Mahalanobis robusta (MCD):"), " mide la distancia al centro de los datos tomando en cuenta la correlación entre variables, con un centro que no se deja arrastrar por los extremos."),
        tags$li(tags$b("Consenso:"), " personas marcadas por al menos 2 de los 3 métodos. Es la lista más confiable.")
      ))
  ),

  nav_panel("Datos",
    card(card_header("Personas marcadas como anomalía (según los filtros)"),
         DTOutput("tabla"),
         downloadButton("descargar", "Descargar CSV"))
  ),

  nav_panel("Acerca de",
    card(
      h4("Sobre el proyecto"),
      p("Este dashboard acompaña el proyecto de detección de anomalías aplicado a la Encuesta de Hogares del INE de Bolivia (base Persona). Se analizan personas ocupadas con ingreso laboral, usando cuatro variables: edad, años de estudio, ingreso laboral (en logaritmo) y horas trabajadas por semana."),
      p("Una anomalía aquí no significa un error ni algo ilegal: es una persona cuya combinación de edad, estudio, ingreso y horas es poco común respecto al resto de la muestra."),
      p(tags$b("Límites:"), " los resultados no usan los factores de expansión de la encuesta, así que los porcentajes describen la muestra y no a toda la población boliviana.")
    )
  )
)

# ---- Servidor -----------------------------------------------------
server <- function(input, output, session) {

  # Aplica el corte elegido a los puntajes ya calculados
  base <- reactive({
    cc <- input$contaminacion / 100
    d  <- datos
    d$f_gmm <- d$score_gmm >= quantile(d$score_gmm, 1 - cc)
    d$f_lof <- d$score_lof >= quantile(d$score_lof, 1 - cc)
    d$f_mcd <- d$score_mcd >= quantile(d$score_mcd, 1 - cc)
    d$n_met <- d$f_gmm + d$f_lof + d$f_mcd
    d$anomalia <- switch(input$metodo,
      "Consenso (2 o más métodos)" = d$n_met >= 2,
      "Cualquier método"           = d$n_met >= 1,
      "GMM"                        = d$f_gmm,
      "LOF"                        = d$f_lof,
      "Mahalanobis robusta (MCD)"  = d$f_mcd)
    d
  })

  filtrado <- reactive({
    d <- base() %>% filter(depto_nombre %in% input$depto,
                           area_nombre %in% input$area,
                           sexo_nombre %in% input$sexo)
    validate(need(nrow(d) > 0, "No hay personas con esos filtros."))
    d
  })

  # ---- Indicadores
  output$kpi_n    <- renderText(format(nrow(filtrado()), big.mark = ","))
  output$kpi_anom <- renderText(format(sum(filtrado()$anomalia), big.mark = ","))
  output$kpi_pct  <- renderText(paste0(round(100 * mean(filtrado()$anomalia), 2), "%"))
  output$kpi_ing  <- renderText({
    d <- filtrado()
    if (sum(d$anomalia) == 0) return("-")
    paste0("Bs ", format(round(median(d$ylab[d$anomalia])), big.mark = ","), " / Bs ",
           format(round(median(d$ylab[!d$anomalia])), big.mark = ","))
  })

  # ---- Resumen
  output$g_depto <- renderPlot({
    d <- filtrado() %>% group_by(depto_nombre) %>%
      summarise(pct = 100 * mean(anomalia), .groups = "drop")
    ggplot(d, aes(reorder(depto_nombre, pct), pct)) +
      geom_col(fill = verde) +
      geom_hline(yintercept = 100 * mean(filtrado()$anomalia), color = rojo, linetype = "dashed") +
      geom_text(aes(label = paste0(round(pct, 1), "%")), hjust = -0.15) +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "% de personas ocupadas", caption = "Línea roja: promedio de los filtros actuales") + tema
  })

  output$g_rasgo <- renderPlot({
    d <- filtrado() %>% filter(anomalia) %>% count(rasgo_dom)
    validate(need(nrow(d) > 0, "No hay anomalías con esos filtros."))
    ggplot(d, aes(reorder(rasgo_dom, n), n)) +
      geom_col(fill = rojo) + geom_text(aes(label = n), hjust = -0.2) +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Personas", caption = "Rasgo en el que más se alejan del promedio") + tema
  })

  # ---- Explorador
  output$g_scatter <- renderPlotly({
    d <- filtrado()
    set.seed(1)
    normales <- d %>% filter(!anomalia) %>% slice_sample(n = min(4000, sum(!d$anomalia)))
    anomalas <- d %>% filter(anomalia)
    nombre <- function(v) names(variables)[variables == v]
    texto <- function(x) paste0(x$depto_nombre, " - ", x$area_nombre, " - ", x$sexo_nombre,
                                "<br>Edad: ", x$edad, " | Estudio: ", x$aestudio, " años",
                                "<br>Ingreso: Bs ", round(x$ylab), " | Horas: ", x$tothrs)
    p <- plot_ly() %>%
      add_markers(data = normales, x = as.formula(paste0("~", input$vx)), y = as.formula(paste0("~", input$vy)),
                  name = "Normal", marker = list(color = gris, size = 5, opacity = 0.5),
                  text = texto(normales), hoverinfo = "text")
    if (nrow(anomalas) > 0) {
      p <- p %>% add_markers(data = anomalas, x = as.formula(paste0("~", input$vx)), y = as.formula(paste0("~", input$vy)),
                             name = "Anomalía", marker = list(color = rojo, size = 7, opacity = 0.8),
                             text = texto(anomalas), hoverinfo = "text")
    }
    p %>% layout(xaxis = list(title = nombre(input$vx)),
                 yaxis = list(title = nombre(input$vy), type = if (input$logy) "log" else "linear"),
                 legend = list(orientation = "h", y = 1.08))
  })

  # ---- Métodos
  output$g_metodos <- renderPlot({
    d <- filtrado()
    r <- data.frame(metodo = c("GMM", "LOF", "MCD", "Consenso"),
                    n = c(sum(d$f_gmm), sum(d$f_lof), sum(d$f_mcd), sum(d$n_met >= 2)))
    ggplot(r, aes(reorder(metodo, n), n, fill = metodo == "Consenso")) +
      geom_col() + geom_text(aes(label = n), hjust = -0.2) + coord_flip() +
      scale_fill_manual(values = c(`FALSE` = verde, `TRUE` = rojo), guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Personas") + tema
  })

  output$g_coinc <- renderPlot({
    d <- filtrado() %>% count(n_met) %>% filter(n_met > 0)
    validate(need(nrow(d) > 0, "No hay anomalías con esos filtros."))
    ggplot(d, aes(factor(n_met), n, fill = factor(n_met))) +
      geom_col() + geom_text(aes(label = n), vjust = -0.4) +
      scale_fill_manual(values = c(`1` = amarillo, `2` = "#E8702A", `3` = rojo), guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = "Número de métodos que marcan a la persona", y = "Personas") + tema
  })

  # ---- Tabla
  tabla_datos <- reactive({
    filtrado() %>% filter(anomalia) %>%
      arrange(desc(n_met), desc(score_gmm)) %>%
      transmute(Departamento = depto_nombre, Area = area_nombre, Sexo = sexo_nombre,
                Edad = edad, `Años de estudio` = aestudio, `Ingreso (Bs)` = round(ylab),
                `Horas/semana` = tothrs, `Ingreso por hora (Bs)` = round(ingreso_hora, 1),
                `Métodos que la marcan` = n_met, `Rasgo dominante` = rasgo_dom)
  })

  output$tabla <- renderDT({
    datatable(tabla_datos(), rownames = FALSE, filter = "top",
              options = list(pageLength = 10, scrollX = TRUE,
                             language = list(search = "Buscar:", lengthMenu = "Mostrar _MENU_",
                                             info = "_START_ a _END_ de _TOTAL_",
                                             paginate = list(previous = "Anterior", `next` = "Siguiente"),
                                             emptyTable = "Sin datos", zeroRecords = "Sin resultados")))
  })

  output$descargar <- downloadHandler(
    filename = function() paste0("anomalias_", Sys.Date(), ".csv"),
    content  = function(file) write_csv(tabla_datos(), file)
  )
}

shinyApp(ui, server)
