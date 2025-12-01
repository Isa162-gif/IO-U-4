# -------------------- FUNCION EPQ --------------------
epq <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * (P/(P - D)))
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 60000
S <- 300
H <- 2.5
P <- 240000

# -------------------- CALCULO ------------------------
Q9 <- epq(D,S,H,P)
print(Q9)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q9*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EPQ - Producción - Ejercicio 9")

abline(v=Q9, col="red", lwd=2)
text(Q9, max(CT)*0.9, paste("EPQ =", round(Q9,2)), col="red")
