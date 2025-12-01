# -------------------- FUNCION EPQ --------------------
epq <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * (P/(P - D)))
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 5000
S <- 500
H <- 15
P <- 20000

# -------------------- CALCULO ------------------------
Q8 <- epq(D,S,H,P)
print(Q8)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q8*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EPQ - Producción - Ejercicio 8")

abline(v=Q8, col="red", lwd=2)
text(Q8, max(CT)*0.9, paste("EPQ =", round(Q8,2)), col="red")
