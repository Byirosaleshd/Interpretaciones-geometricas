# Script para generar reporte paso a paso en texto

# Datos Ejercicio 1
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

# Abrir archivo para escribir
sink("reporte.txt")

cat("REPORTE PASO A PASO - INTERPRETACIONES GEOMÉTRICAS\n\n")

cat("EJERCICIO 1: 11 Alumnos, 4 Materias\n\n")
cat("Matriz X:\n")
print(X)
cat("\nMatriz X^T X:\n")
XtX <- round(t(X) %*% X, 2)
print(XtX)
cat("\nAutovalores:\n")
eig <- eigen(XtX)
autovalores <- round(eig$values, 2)
print(autovalores)
cat("\nAutovectores:\n")
autovectores <- round(eig$vectors, 2)
print(autovectores)
cat("\nPrimer autovector v1:\n")
v1 <- round(autovectores[, 1], 2)
print(v1)
cat("\nComponentes de proyección 1D:\n")
Y1 <- round(X %*% v1, 2)
print(data.frame(Alumno = rownames(X), Y1 = Y1))
cat("\nProyecciones 2D:\n")
Y12 <- round(X %*% autovectores[, 1:2], 2)
print(data.frame(Alumno = rownames(X), Comp1 = Y12[,1], Comp2 = Y12[,2]))
cat("\nInterpretación: El subespacio 1D minimiza distancias, clasificando por preferencias. El 2D captura más varianza.\n\n")

cat("EJERCICIO 2: Notas en 3 Materias\n\n")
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
cat("Matriz de Notas:\n")
print(X_notas)
cat("\nMedias:\n")
medias <- round(colMeans(X_notas), 2)
print(medias)
cat("\nMatriz Centrada:\n")
X_centrada <- round(X_notas - matrix(medias, nrow = 10, ncol = 3, byrow = TRUE), 2)
print(X_centrada)
cat("\nInterpretación: La centrada facilita ver variabilidades relativas.\n\n")

sink()

cat("Reporte generado: reporte.txt\n")