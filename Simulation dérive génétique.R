# Paramètres de la simulation
N <- 300  # Taille de la population (modifiable)
generations <- 2000  # Nombre de générations (modifiable)
simulations <- 10  # Nombre de simulations (modifiable)
initial_freq <- 0.5  # Fréquence initiale de l'allèle (modifiable)

# Définir une fonction pour simuler la dérive génétique
simulate_drift <- function(N, generations, initial_freq) {
  # Initialiser la fréquence de l'allèle avec la valeur de initial_freq
  freq <- initial_freq
  
  # Liste pour stocker les fréquences à chaque génération
  freq_history <- numeric(generations + 1)  # +1 pour inclure la génération 0
  
  # La première génération est simplement la fréquence initiale
  freq_history[1] <- freq
  
  # Boucle pour chaque génération après la génération 0
  for (gen in 2:(generations + 1)) {
    # On simule la dérive génétique en échantillonnant N individus
    # La fréquence peut augmenter ou diminuer selon la distribution binomiale
    # Pour la dérive génétique, il faut prendre un nombre total de gènes = 2 * N
    # car chaque individu est diploïde (2 gènes par individu).
    count_alles <- rbinom(1, 2 * N, freq)  # 2 * N car la population est diploïde
    freq <- count_alles / (2 * N)  # Fréquence dans la génération suivante
    
    # Sauvegarder la fréquence dans l'historique
    freq_history[gen] <- freq
  }
  
  return(freq_history)
}


# Définir des couleurs différentes pour chaque simulation
colors <- rainbow(simulations)

# Effectuer 10 simulations
plot(0:generations, type = "n", ylim = c(0, 1), xlab = "Génération", ylab = "Fréquence de l'allèle", 
     main = paste("Simulations de la dérive génétique pour N =", N), cex.main = 1.5) 

# Effectuer les 10 simulations et ajouter les courbes sur le même graphique
for (i in 1:simulations) {
  freq_history <- simulate_drift(N, generations, initial_freq)
  
  # Tracer la trajectoire de la fréquence de l'allèle sur le même graphique avec une couleur différente
  lines(0:generations, freq_history, col = colors[i], lwd = 2)
}

# Ajouter une légende pour les simulations
legend("topright", legend = paste("Simulation", 1:simulations), col = colors, lty = 1, lwd = 2, cex = 0.8)


