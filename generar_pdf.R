# Script para generar HTML del reporte (cambiar a PDF si tienes pandoc/LaTeX)

# Instalar rmarkdown si no está
if(!require("rmarkdown")) install.packages("rmarkdown", repos='https://cran.rstudio.com/')

library(rmarkdown)

# Renderizar el reporte a HTML (cambiar a pdf_document si tienes pandoc)
render("reporte.Rmd", output_format = "html_document")

# Mensaje
cat("HTML generado: reporte.html\n")