# ============================================
# APP SHINY - INTERPRETACIONES GEOMÉTRICAS
# Subespacios de mejor ajuste y representaciones
# ============================================

# Instalar paquetes necesarios si no están
if(!require("shiny")) install.packages("shiny", repos='https://cran.rstudio.com/')
if(!require("plotly")) install.packages("plotly", repos='https://cran.rstudio.com/')
if(!require("DT")) install.packages("DT", repos='https://cran.rstudio.com/')
if(!require("shinythemes")) install.packages("shinythemes", repos='https://cran.rstudio.com/')
if(!require("scatterplot3d")) install.packages("scatterplot3d", repos='https://cran.rstudio.com/')

library(shiny)
library(plotly)
library(DT)
library(shinythemes)
library(scatterplot3d)

# Datos para Ejercicio 1
X <- matrix(c(
  1,-1,-1,1,
  1,0,-1,0,
  1,0,-1,1,
  1,-1,-1,1,
  0,0,-1,1,
  1,0,0,0,
  1,0,-1,1,
  1,0,-1,1,
  1,1,-1,1,
  1,-1,0,0,
  1,0,0,1
), nrow = 11, byrow = TRUE)
colnames(X) <- c("Algebra II", "Matematica IV", "Introduccion a la Economia", "Probabilidad II")
rownames(X) <- LETTERS[1:11]

XtX <- round(t(X) %*% X, 2)
eig <- eigen(XtX)
autovalores <- round(eig$values, 2)
autovectores <- round(eig$vectors, 2)
v1 <- round(autovectores[, 1], 2)
Y1 <- round(X %*% v1, 2)
Y12 <- round(X %*% autovectores[, 1:2], 2)
Y12_df <- data.frame(Alumno = rownames(X), Comp1 = Y12[,1], Comp2 = Y12[,2])

# Datos para Ejercicio 2
X_notas <- matrix(c(
  10,12,14,
  12,14,15,
  6,10,12,
  6,8,10,
  8,10,12,
  7,5,10,
  12,10,12,
  11,14,16,
  13,18,19,
  5,9,10
), nrow = 10, byrow = TRUE)
colnames(X_notas) <- c("Matematica I", "Estadistica I", "Computacion I")
rownames(X_notas) <- LETTERS[1:10]

medias <- round(colMeans(X_notas), 2)
X_centrada <- round(X_notas - matrix(medias, nrow = 10, ncol = 3, byrow = TRUE), 2)

# UI
ui <- fluidPage(
  theme = shinytheme("cerulean"),
  tags$head(
    tags$style(HTML("
      .title-panel {
        background-color: #2c3e50;
        color: white;
        padding: 20px;
        text-align: center;
        font-size: 24px;
        font-weight: bold;
      }
      .tab-content {
        padding: 20px;
      }
      h3 {
        color: #34495e;
        border-bottom: 2px solid #3498db;
        padding-bottom: 10px;
      }
      .plotly {
        border: 1px solid #ddd;
        border-radius: 5px;
      }
    "))
  ),
  div(class = "title-panel", "Interpretaciones Geométricas - Álgebra Lineal II"),
  tabsetPanel(
    tabPanel("Ejercicio 1: 11 Alumnos, 4 Materias",
             fluidRow(
               column(6,
                      h3("Matriz X^T X"),
                      DTOutput("xtx_table")
               ),
               column(6,
                      h3("Autovalores"),
                      verbatimTextOutput("autovalores"),
                      h3("Primer Autovector (v1)"),
                      verbatimTextOutput("v1")
               )
             ),
             fluidRow(
               column(6,
                      h3("Autovectores"),
                      DTOutput("autovectores_table")
               ),
               column(6,
                      h3("Componentes de Proyección (1D)"),
                      DTOutput("y1_table")
               )
             ),
             h3("Proyecciones en Plano 2D"),
             DTOutput("y12_table"),
             h3("Gráfico Interactivo de Proyecciones"),
             plotlyOutput("plot_2d", height = "500px"),
             h4("Interpretación del Subespacio Unidimensional de Mejor Ajuste"),
             p("El subespacio unidimensional de mejor ajuste es la recta generada por el primer autovector v1, asociado al mayor autovalor. Esta recta minimiza la suma de cuadrados de las distancias de los puntos (filas de X) a la recta. Los componentes de proyección Y1 indican la posición de cada alumno en esta recta, permitiendo clasificarlos según sus preferencias en las materias. Por ejemplo, valores positivos altos indican preferencia por Algebra II y baja por Introducción a la Economía, etc."),
             h4("Interpretación del Subespacio Bidimensional de Mejor Ajuste"),
             p("El subespacio bidimensional es el plano generado por los dos primeros autovectores (v1 y v2), asociados a los dos mayores autovalores. Este plano captura más varianza (suma de autovalores ~23 + 4 = 27, bondad ~27/27=100% para este caso reducido). Las proyecciones Y12 permiten visualizar en 2D la relación entre alumnos, agrupándolos por similitudes en preferencias. El gráfico muestra clusters basados en combinaciones de las 4 variables.")
    ),
    tabPanel("Ejercicio 2: Notas en 3 Materias",
             fluidRow(
               column(6,
                      h3("Matriz de Notas"),
                      DTOutput("notas_table"),
                      h3("Medias"),
                      verbatimTextOutput("medias")
               ),
               column(6,
                      h3("Matriz Centrada"),
                      DTOutput("centrada_table")
               )
             ),
             h3("Gráfico 3D Original"),
             plotlyOutput("plot_3d_original", height = "500px"),
             h3("Gráfico 3D Original (Estático)"),
             plotOutput("plot_3d_original_static", height = "500px"),
             h3("Gráfico 3D Centrado"),
             plotlyOutput("plot_3d_centrado", height = "500px"),
             h3("Gráfico 3D Centrado (Estático)"),
             plotOutput("plot_3d_centrado_static", height = "500px"),
             h4("Comparación de Representaciones Gráficas"),
             p("La representación original muestra los puntos en el espacio absoluto, con el punto medio en las medias aritméticas (rojo en interactivo). La centrada traslada el origen al centro de masa, facilitando ver variabilidades relativas y relaciones entre variables sin sesgo de medias. Los puntos centrados revelan mejor clusters o patrones, como alumnos con notas altas/bajas consistentes.")
    )
   )
  )

# Server
server <- function(input, output) {
  # Ejercicio 1
  output$xtx_table <- renderDT({ datatable(XtX, options = list(dom = 'tp')) })
  output$autovalores <- renderPrint({ autovalores })
  output$autovectores_table <- renderDT({ datatable(autovectores, options = list(dom = 'tp')) })
  output$v1 <- renderPrint({ v1 })
  output$y1_table <- renderDT({ datatable(data.frame(Alumno = rownames(X), Y1 = Y1), options = list(dom = 'tp')) })
  output$y12_table <- renderDT({ datatable(Y12_df, options = list(dom = 'tp')) })
  output$plot_2d <- renderPlotly({
    plot_ly(Y12_df, x = ~Comp1, y = ~Comp2, type = 'scatter', mode = 'markers+text',
            text = ~Alumno, textposition = "top center",
            marker = list(size = 10, color = 'rgba(255, 182, 193, .9)', line = list(color = 'rgba(152, 0, 0, .8)', width = 2))) %>%
      layout(title = "Proyección de Alumnos en el Plano de Mejor Ajuste",
             xaxis = list(title = "Componente 1", gridcolor = '#bdbdbd'),
             yaxis = list(title = "Componente 2", gridcolor = '#bdbdbd'),
             plot_bgcolor = '#f7f7f7')
  })

  # Ejercicio 2
  output$notas_table <- renderDT({ datatable(X_notas, options = list(dom = 'tp')) })
  output$medias <- renderPrint({ medias })
  output$centrada_table <- renderDT({ datatable(X_centrada, options = list(dom = 'tp')) })
  output$plot_3d_original <- renderPlotly({
    plot_ly(x = X_notas[,1], y = X_notas[,2], z = X_notas[,3], type = 'scatter3d', mode = 'markers',
            marker = list(size = 5, color = 'blue', opacity = 0.8)) %>%
      add_markers(x = medias[1], y = medias[2], z = medias[3], marker = list(size = 8, color = 'red', symbol = 'diamond')) %>%
      layout(title = "Puntos Fila en R3 (Notas) - Punto Rojo: Medias",
             scene = list(xaxis = list(title = "Matematica I", gridcolor = '#bdbdbd'),
                          yaxis = list(title = "Estadistica I", gridcolor = '#bdbdbd'),
                          zaxis = list(title = "Computacion I", gridcolor = '#bdbdbd'),
                          bgcolor = '#f7f7f7'))
  })
  output$plot_3d_centrado <- renderPlotly({
    plot_ly(x = X_centrada[,1], y = X_centrada[,2], z = X_centrada[,3], type = 'scatter3d', mode = 'markers',
            marker = list(size = 5, color = 'green', opacity = 0.8)) %>%
      layout(title = "Puntos Fila Centrados en R3",
             scene = list(xaxis = list(title = "Matematica I (centrada)", gridcolor = '#bdbdbd'),
                          yaxis = list(title = "Estadistica I (centrada)", gridcolor = '#bdbdbd'),
                          zaxis = list(title = "Computacion I (centrada)", gridcolor = '#bdbdbd'),
                          bgcolor = '#f7f7f7'))
  })
  output$plot_3d_original_static <- renderPlot({
    s <- scatterplot3d(X_notas, pch = 19, color = "blue", main = "Puntos Fila en R3 (Notas) - Estático",
                       xlab = "Matematica I", ylab = "Estadistica I", zlab = "Computacion I")
    s$points3d(medias[1], medias[2], medias[3], col = "red", pch = 17, cex = 2)
  })
  output$plot_3d_centrado_static <- renderPlot({
    scatterplot3d(X_centrada, pch = 19, color = "green", main = "Puntos Fila Centrados en R3 - Estático",
                  xlab = "Matematica I (centrada)", ylab = "Estadistica I (centrada)", zlab = "Computacion I (centrada)")
  })
}

# Run the app
shinyApp(ui = ui, server = server)