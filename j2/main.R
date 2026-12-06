test_1 <- readLines("j2/texte_test1.txt")
test_2 <- readLines("j2/texte_test2.txt")
test_3 <- readLines("j2/texte_test3.txt")
partie1 <- readLines("j2/texte_enonce1.txt")
partie2 <- readLines("j2/texte_enonce2")


pattern <- c("r", "o", "y", "g", "b", "v")


calcul_p1 <- function(programme) {
  
  instructions <- strsplit(programme, "")[[1]]
  position_couleur_programme <- 0
  distance <- 0
  
  for (etape_instruction in instructions) {
    position_pattern <- match(etape_instruction, pattern) - 1
    deplacement <- (position_pattern - position_couleur_programme) %% 6
    
    if (deplacement == 0) {
      deplacement <- 6
    }
    distance <- distance + deplacement
    position_couleur_programme <- position_pattern
  }
  return(distance)
}

calcul_p1(test_1) == 11
calcul_p1(test_2) == 30
calcul_p1(test_3) == 35

calcul_p1(partie1)

calcul_p2 <- function(programme) {
  
  instructions <- strsplit(programme, "")[[1]]
  
  #décompte des instructions disponibles dans le programme, on précise nbins = 6 pour s'assurer d'avoir un vecteur de 6 éléments
  stock_couleurs <- tabulate(match(instructions, pattern), nbins = 6)
  
  position_couleur_programme <- 0
  distance <- 0
  
  # tant qu'il reste des instructions non utilisées dans le programme ,
  # on essaie de trouver parmi ces dernières laquelle  maximise la distance parcourue
  while (sum(stock_couleurs) > 0) {
    
    positions_possibles <- which(stock_couleurs > 0) - 1
    
    deplacements <- (positions_possibles - 
                       position_couleur_programme) %% 6
    
    deplacements[deplacements == 0] <- 6
    
    meilleur_indice <- which.max(deplacements)
    
    deplacement <- deplacements[meilleur_indice]
    position_pattern <- positions_possibles[meilleur_indice]
    
    distance <- distance + deplacement
    position_couleur_programme <- position_pattern
    
    stock_couleurs[position_pattern + 1] <-
      stock_couleurs[position_pattern + 1] - 1
  }
  
  return(distance)
}

calcul_p2(partie2)