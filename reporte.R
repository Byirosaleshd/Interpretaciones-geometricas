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

cat("EJERCICIO 3: SVD Ejemplo\n\n")
X_svd <- matrix(c(1, 2,
                  0, 2,
                  -1, 1), nrow = 3, byrow = TRUE)
cat("Matriz X:\n")
print(X_svd)
cat("\nX^T X:\n")
XtX_svd <- round(t(X_svd) %*% X_svd, 2)
print(XtX_svd)
cat("\nAutovalores:\n")
eig_svd <- eigen(XtX_svd)
lambda <- round(eig_svd$values, 2)
print(lambda)
cat("\nMatriz V:\n")
V <- round(eig_svd$vectors, 2)
print(V)
cat("\nMatriz D:\n")
D <- round(diag(sqrt(lambda)), 2)
print(D)
cat("\nMatriz U:\n")
U <- round(X_svd %*% V %*% solve(D), 2)
print(U)
cat("\nNorma de Frobenius:\n")
norma_F <- round(sqrt(sum(lambda)), 2)
print(norma_F)
cat("\nBondad q=1:\n")
bondad_q1 <- round(sum(lambda[1]) / sum(lambda) * 100, 2)
print(bondad_q1)
cat("\nBondad q=2:\n")
bondad_q2 <- round(sum(lambda[1:2]) / sum(lambda) * 100, 2)
print(bondad_q2)
cat("\nX tilde q=1:\n")
X_tilde1 <- round(U[,1] %*% t(V[,1]) * sqrt(lambda[1]), 2)
print(X_tilde1)
cat("\nX tilde q=2:\n")
X_tilde2 <- round(U %*% D %*% t(V), 2)
print(X_tilde2)
cat("\nInterpretación: SVD descompone X, bondad indica varianza explicada.\n")

sink()

cat("Reporte generado: reporte.txt\n")