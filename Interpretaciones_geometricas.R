# ============================================
# SCRIPT COMPLETO - ALGEBRA LINEAL II
# Subespacios de mejor ajuste y representaciones
# ============================================

# ----------------------------
# EJERCICIO 1: 11 ALUMNOS, 4 MATERIAS
# ----------------------------

# Matriz de apreciaciones de dificultad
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

colnames(X) <- c("AlgebraII", "MatIV", "IntroEco", "ProbII")
rownames(X) <- LETTERS[1:11]

# 1) Matriz XtX
XtX <- t(X) %*% X
XtX

# 2) Autovalores y autovectores
eig <- eigen(XtX)
autovalores <- eig$values
autovectores <- eig$vectors

autovalores
autovectores

# 3) Primer autovector (recta de mejor ajuste)
v1 <- autovectores[, 1]
v1

# 4) Componentes de proyección sobre la recta L_v1
Y1 <- X %*% v1
Y1_df <- data.frame(Alumno = rownames(X), Y1 = as.numeric(Y1))
Y1_df

# 5) Plano bidimensional de mejor ajuste (primeros dos autovectores)
V2 <- autovectores[, 1:2]   # V1 y V2
Y12 <- X %*% V2

colnames(Y12) <- c("Comp1", "Comp2")
Y12_df <- data.frame(Alumno = rownames(X), Y12)
Y12_df

# Gráfico en el plano de mejor ajuste
plot(Y12_df$Comp1, Y12_df$Comp2,
     xlab = "Componente 1 (Lv1)",
     ylab = "Componente 2 (Lv2)",
     main = "Proyección de alumnos en el plano de mejor ajuste",
     pch = 19)
text(Y12_df$Comp1, Y12_df$Comp2, labels = Y12_df$Alumno, pos = 3)


# ----------------------------
# EJERCICIO 2: NOTAS EN 3 MATERIAS
# ----------------------------

if(!require("scatterplot3d")) install.packages("scatterplot3d", repos='https://cran.rstudio.com/')
library(scatterplot3d)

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

colnames(X_notas) <- c("MatI", "EstI", "CompI")
rownames(X_notas) <- LETTERS[1:10]

# a) Representación en R3
s <- scatterplot3d(X_notas,
              pch = 19,
              color = "blue",
              main = "Puntos fila en R3 (Notas)",
              xlab = "Matemática I",
              ylab = "Estadística I",
              zlab = "Computación I")

# Punto de medias
medias <- colMeans(X_notas)
medias

# Agregar punto de medias al gráfico
s$points3d(medias[1], medias[2], medias[3], col = "red", pch = 17, cex = 2)

# b) Matriz centrada
X_centrada <- X_notas - matrix(medias, nrow = 10, ncol = 3, byrow = TRUE)
X_centrada

# Representación gráfica de la matriz centrada
scatterplot3d(X_centrada,
              pch = 19,
              color = "green",
              main = "Puntos fila centrados en R3",
              xlab = "Matemática I (centrada)",
              ylab = "Estadística I (centrada)",
              zlab = "Computación I (centrada)")

# El origen ahora representa el punto de medias

# c) Comparación: En la representación original, los puntos están alrededor de las medias,
# en la centrada, el origen es el centro de masa, facilitando ver variabilidades.


# ----------------------------
# EJERCICIO 3: DESCOMPOSICIÓN EN VALORES SINGULARES - EJEMPLO
# ----------------------------

# Matriz del ejemplo
X_svd <- matrix(c(1, 2,
                  0, 2,
                  -1, 1), nrow = 3, byrow = TRUE)

# XtX
XtX_svd <- t(X_svd) %*% X_svd
XtX_svd

# Autovalores y autovectores de XtX
eig_svd <- eigen(XtX_svd)
lambda <- eig_svd$values
V <- eig_svd$vectors

lambda
V

# D = diag(sqrt(lambda))
D <- diag(sqrt(lambda))
D

# U = X %*% V %*% solve(D)
U <- X_svd %*% V %*% solve(D)
U

# Verificación: X ≈ U %*% D %*% t(V)
X_approx <- U %*% D %*% t(V)
X_approx
X_svd

# Norma de Frobenius
norma_F <- sqrt(sum(lambda))
norma_F

# Bondad de aproximación para q=1
bondad_q1 <- sum(lambda[1]) / sum(lambda) * 100
bondad_q1

# Para q=2
bondad_q2 <- sum(lambda[1:2]) / sum(lambda) * 100
bondad_q2

# Matrices aproximadas
# Para q=1
X_tilde1 <- U[,1] %*% t(V[,1]) * sqrt(lambda[1])
X_tilde1

# Para q=2
X_tilde2 <- U %*% D %*% t(V)
X_tilde2

# La aproximación de rango 1 es mejor ya que explica más varianza (bondad_q1 > bondad_q2? Wait, no, q2 explica más)
# Wait, bondad_q2 should be higher.
# In the PDF, it says for each, but since q=2 is full rank, bondad=100.
# But the question is which is more adequate, probably q=1 if sufficient.

# Nota: Para q=1, bondad ≈ 83.5%, para q=2=100%. Depende del criterio, pero si se quiere reducción, q=1 explica 83.5%.

# b) Matriz centrada
Xc <- scale(X_notas, center = TRUE, scale = FALSE)

scatterplot3d(Xc,
              pch = 19,
              color = "darkgreen",
              main = "Datos centrados en R3",
              xlab = "MatI centrada",
              ylab = "EstI centrada",
              zlab = "CompI centrada")

