#Exercice 1
getwd()
# (1) Commandes de base
runif(5)
rnorm(5)
rnorm(5, 10, 1)

# (2) Loi exponentielle E(4) - 300 observations
data.exp <- rexp(300, rate = 4)

# (3) Loi de Poisson P(2) - 300 observations
data.pois <- rpois(300, lambda = 2)
# (4) Densité
dnorm(0)
# (5) P(X <= 0) pour X ~ N(0,5)
pnorm(0, mean = 0, sd = sqrt(5))

# (6) Densité E(4) sur [0,4] + histogramme + superposition
x_seq <- seq(0, 4, length.out = 100)
hist(data.exp, probability = TRUE, breaks = 30,
     main = "Histogramme data.exp vs densité E(4)",
     xlab = "x", col = "lightblue", border = "white")
lines(x_seq, dexp(x_seq, rate = 4), col = "red", lwd = 2)
# Je peux donc commenter que :La densité théorique colle à l'histogramme -> cohérence avec E(4)

# (7) Loi de Poisson P(2) : probabilités théoriques vs empiriques
k_vals <- 0:10
prob_theo <- dpois(k_vals, lambda = 2)
plot(table(data.pois) / 300, type = "h", lwd = 3, col = "steelblue",
     main = "Fréquences empiriques vs P(X=k) pour P(2)",
     xlab = "k", ylab = "Probabilité")
lines(k_vals, prob_theo, type = "p", col = "black", pch = 19, cex = 1.2)
legend("topright", legend = c("Empirique", "Théorique"),
       col = c("steelblue", "black"), lty = c(1, NA), pch = c(NA, 19))

#  Exercice 2 : Loi des Grands Nombres (LGN) 

N <- 6000

plot_lgn <- function(simulations, esperance, titre) {
  moy_cum <- cumsum(simulations) / seq_along(simulations)
  plot(1:N, moy_cum, type = "l", col = "steelblue",
       main = titre, xlab = "n", ylab = "Moyenne cumulée",
       ylim = range(c(moy_cum, esperance)) * c(0.9, 1.1))
  abline(h = esperance, col = "red", lwd = 2, lty = 2)
  legend("topright", legend = paste("E[X] =", esperance),
         col = "red", lty = 2, lwd = 2)
}
# 1 - Loi exponentielle Exp(10) : E[X] = 1/10 = 0.1, Var = 1/100
X_exp <- rexp(N, rate = 10)
plot_lgn(X_exp, esperance = 0.1, titre = "LGN - Loi exponentielle Exp(10)")
cat("Variance théorique Exp(10) :", 1/100, "\n")
cat("Variance empirique  Exp(10) :", var(X_exp), "\n")

# 2 - Loi normale N(20, 9) : E[X] = 20, Var = 9
X_norm <- rnorm(N, mean = 20, sd = 3)
plot_lgn(X_norm, esperance = 20, titre = "LGN - Loi normale N(20, 9)")
cat("Variance théorique N(20,9) :", 9, "\n")
cat("Variance empirique  N(20,9) :", var(X_norm), "\n")

# 3 - Loi uniforme U[0,10] : E[X] = 5, Var = 100/12
X_unif <- runif(N, min = 0, max = 10)
plot_lgn(X_unif, esperance = 5, titre = "LGN - Loi uniforme U[0,10]")
cat("Variance théorique U[0,10] :", 100/12, "\n")
cat("Variance empirique  U[0,10] :", var(X_unif), "\n")

# 4 - Loi de Poisson P(4) : E[X] = 4, Var = 4
X_pois <- rpois(N, lambda = 4)
plot_lgn(X_pois, esperance = 4, titre = "LGN - Loi de Poisson P(4)")
cat("Variance théorique P(4) :", 4, "\n")
cat("Variance empirique  P(4) :", var(X_pois), "\n")

# 5 - Loi de Cauchy(5) : AUCUNE convergence (pas d'espérance finie)
X_cauchy <- rcauchy(N, location = 0, scale = 5)
moy_cauchy <- cumsum(X_cauchy) / seq_along(X_cauchy)
plot(1:N, moy_cauchy, type = "l", col = "darkorange",
     main = "LGN - Loi de Cauchy(5) : pas de convergence",
     xlab = "n", ylab = "Moyenne cumulée")
abline(h = 0, col = "black", lty = 2)

#Exercice 3 : Multiples trajectoires de convergence

# Je fais une illustration LGN avec 50 trajectoires - Exp(2)
Nfin <- 5000
X    <- rexp(Nfin, 2)
Y    <- cumsum(X) / 1:Nfin

plot(1:Nfin, Y, type = "l", ylim = c(0, 1),
     xlab = "n", ylab = "Moyenne empirique",
     main = "50 trajectoires de convergence - Exp(2)",
     col = 1)

for (i in 2:50) {
  X <- rexp(Nfin, 2)
  Y <- cumsum(X) / 1:Nfin
  lines(1:Nfin, Y, col = i)
}
abline(h = 0.5, col = "black", lwd = 3, lty = 2)
legend("topright", legend = "E[X] = 0.5", col = "black", lty = 2, lwd = 2)

#Exercice 4 : Application empirique (TD4 - Ex3)
# On prend donc d'abord l'exercice 3 du TD4 : lancer d'un dé équilibré, X = résultat
# E[X] = 3.5, Var[X] = 35/12

N4    <- 10000
de    <- sample(1:6, size = N4, replace = TRUE)
moy4  <- cumsum(de) / 1:N4

plot(1:N4, moy4, type = "l", col = "purple",
     main = "LGN - Dé équilibré (TD4 Ex3)",
     xlab = "n", ylab = "Moyenne cumulée")
abline(h = 3.5, col = "red", lwd = 2, lty = 2)
legend("topright", legend = "E[X] = 3.5", col = "red", lty = 2)

cat("E[X] théorique   :", 3.5, "\n")
cat("E[X] empirique   :", mean(de), "\n")
cat("Var[X] théorique :", 35/12, "\n")
cat("Var[X] empirique :", var(de), "\n")



#  Exercice 5 : Modèle de Black-Scholes 

S0    <- 100
r     <- 0.05
sigma <- 0.20
K     <- 102
T_mat <- 200      # maturité en jours (trading days)

# Q1 & Q2 : Simulation de W_1 à W_200 et S_1 à S_200
# W_t ~ N(0, t) -> incrément W_t - W_{t-1} ~ N(0,1)

dt        <- 1
increments <- rnorm(T_mat, mean = 0, sd = sqrt(dt))
W         <- cumsum(increments)                       # W_1 ... W_200
t_seq     <- 1:T_mat
S         <- S0 * exp((r - sigma^2 / 2) * t_seq + sigma * W)

# Q3 : Tracé de l'évolution de S

plot(0:T_mat, c(S0, S), type = "l", col = "darkgreen", lwd = 2,
     main = "Trajectoire de l'action S - Black-Scholes",
     xlab = "t (jours)", ylab = "Prix de l'action")
abline(h = S0, col = "grey", lty = 2)

# Q5 : Valeur théorique de S_T

# E[S_T] = S0 * exp(r * T)
E_ST <- S0 * exp(r * T_mat)
cat("E[S_T] théorique :", round(E_ST, 4), "\n")

# Q6 : 10 000 simulations de S_T
n_sim <- 10000
W_T   <- rnorm(n_sim, mean = 0, sd = sqrt(T_mat))
S_T   <- S0 * exp((r - sigma^2 / 2) * T_mat + sigma * W_T)

cat("Moyenne empirique de S_T :", round(mean(S_T), 4), "\n")

hist(S_T, breaks = 100, probability = TRUE, col = "lightyellow",
     main = "Distribution empirique de S_T",
     xlab = "S_T")

# Q7 : 10 000 simulations du Pay-off

payoff <- pmax(S_T - K, 0)
cat("Moyenne empirique du Pay-off :", round(mean(payoff), 4), "\n")

hist(payoff, breaks = 100, col = "lightyellow",
     main = "Distribution du Pay-off (S_T - K)+",
     xlab = "Pay-off")

# Q8 : Approximation Monte-Carlo du prix du Call
C_MC <- exp(-r * T_mat) * mean(payoff)
cat("Prix du Call (Monte-Carlo) :", round(C_MC, 4), "\n")

# Q9 : Log-rendements ln(S_{t+1}/S_t)

log_rendements <- diff(log(c(S0, S)))
cat("Moyenne des log-rendements   :", round(mean(log_rendements), 6), "\n")
cat("Variance des log-rendements  :", round(var(log_rendements), 6), "\n")
cat("Valeur théorique (r - sig²/2):", round(r - sigma^2 / 2, 6), "\n")
# ln(S_{t+1}/S_t) ~ N((r - sigma²/2)*dt, sigma²*dt) -> loi des log-rendements

hist(log_rendements, breaks = 30, probability = TRUE,
     col = "lightblue", main = "Histogramme des log-rendements",
     xlab = "ln(S_{t+1}/S_t)")
curve(dnorm(x, mean = r - sigma^2/2, sd = sigma),
      add = TRUE, col = "black", lwd = 2)
legend("topright", legend = "N(r - σ²/2, σ²)", col = "red", lwd = 2)

# TCL : Théorème Central Limite 

# Exercice TCL 1 :qui porte sur la loi de Poisson P(4)

Nsim  <- 3000
n_rep <- 10000

# Q1-Q2 : E[Xi] = 4, Var[Xi] = 4 (Poisson(4))
E_Xi   <- 4
Var_Xi <- 4

# Q3 : E[X_bar_n] = 4, Var[X_bar_n] = 4/Nsim
E_Xbar   <- E_Xi
Var_Xbar <- Var_Xi / Nsim

cat("E[Xi]        =", E_Xi, "\n")
cat("Var[Xi]      =", Var_Xi, "\n")
cat("E[X_bar_n]   =", E_Xbar, "\n")
cat("Var[X_bar_n] =", Var_Xbar, "\n")

# Q4-Q5 : Y_n = (X_bar_n - E[X_bar]) / sqrt(Var[X_bar]) -> N(0,1)
y_tcl <- numeric(n_rep)
for (i in 1:n_rep) {
  Xi        <- rpois(Nsim, lambda = 4)
  Xbar      <- mean(Xi)
  y_tcl[i]  <- (Xbar - E_Xbar) / sqrt(Var_Xbar)
}

# Q6 : Histogramme de y
hist(y_tcl, breaks = 80, probability = TRUE, col = "lightblue",
     main = "TCL - Convergence vers N(0,1) (Poisson, n=3000, 10000 rép.)",
     xlab = "Y")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
legend("topright", legend = "N(0,1) théorique", col = "red", lwd = 2)
# L'histogramme suit parfaitement la courbe normale -> TCL illustré

# Q7 : Fonction de répartition empirique vs N(0,1)

plot(ecdf(y_tcl), main = "CDF empirique vs N(0,1)",
     xlab = "y", ylab = "F(y)", col = "steelblue")
curve(pnorm(x), add = TRUE, col = "red", lwd = 2, lty = 2)
legend("topleft", legend = c("CDF empirique", "N(0,1) théorique"),
       col = c("steelblue", "red"), lty = c(1, 2), lwd = 2)
# Convergence de la CDF empirique -> illustre le théorème de Glivenko-Cantelli



# Exercice TCL 2 : Je refais la répétition avec 4 autres lois

par(mfrow = c(2, 2))

lois <- list(
  list(sim = function(n) rexp(n, rate = 2),     mu = 0.5,  sig2 = 0.25,  nom = "Exp(2)"),
  list(sim = function(n) runif(n, 0, 10),       mu = 5,    sig2 = 100/12, nom = "U[0,10]"),
  list(sim = function(n) rnorm(n, 10, 2),       mu = 10,   sig2 = 4,      nom = "N(10,4)"),
  list(sim = function(n) rbinom(n, size=20, p=0.3), mu = 6, sig2 = 4.2,   nom = "Bin(20,0.3)")
)

for (loi in lois) {
  y_vec <- numeric(n_rep)
  for (i in 1:n_rep) {
    Xi       <- loi$sim(Nsim)
    Xbar     <- mean(Xi)
    y_vec[i] <- (Xbar - loi$mu) / sqrt(loi$sig2 / Nsim)
  }
  hist(y_vec, breaks = 60, probability = TRUE, col = "lightgray",
       main = paste("TCL -", loi$nom), xlab = "Y")
  curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
}

par(mfrow = c(1, 1))