
test_1 <- readLines("j7/texte_test1.txt")
partie1 <- readLines("j7/texte_enonce1.txt")

calcul_p1 <- function(programme) {
  
  coordonnees <- data.frame(
    nom = character(),
    x = numeric(),
    y = numeric(),
    stringsAsFactors = FALSE
  )
  
  # étape 1 - récupération des coordonnées définies explicitement (is at)
  
  for (ligne in programme) {
    
    if (grepl(" is at ", ligne, fixed = TRUE)) {
      
      elements <- strsplit(ligne, " is at ", fixed = TRUE)[[1]]
      
      nom <- trimws(elements[1])
      
      valeurs <- as.numeric(
        strsplit(elements[2], ",", fixed = TRUE)[[1]]
      )
      
      coordonnees <- rbind(
        coordonnees,
        data.frame(
          nom = nom,
          x = valeurs[1],
          y = valeurs[2]
        )
      )
    }
  }
  
  # étape 2 -  calcul des coordonnées définies par d'autres points
  
  nouveau_point <- TRUE
  
  while (nouveau_point) {
    
    nouveau_point <- FALSE
    
    for (ligne in programme) {
      
      # B is +17,-161 from A
      # depuis un aure point
      
      if (grepl(" from ", ligne, fixed = TRUE)) {
        
        elements <- strsplit(ligne, " is ", fixed = TRUE)[[1]]
        
        point_arrivee <- trimws(elements[1])
        
        parties <- strsplit(elements[2], " from ", fixed = TRUE)[[1]]
        
        point_depart <- trimws(parties[2])
        
        if (point_depart %in% coordonnees$nom &&
            !(point_arrivee %in% coordonnees$nom)) {
          
          delta <- as.numeric(
            strsplit(parties[1], ",", fixed = TRUE)[[1]]
          )
          
          reference <- coordonnees[
            coordonnees$nom == point_depart, ]
          
          coordonnees <- rbind(
            coordonnees,
            data.frame(
              nom = point_arrivee,
              x = reference$x + delta[1],
              y = reference$y + delta[2]
            )
          )
          
          nouveau_point <- TRUE
        }
      }
      
      # D is between E and B
      # défini comme équidistant de deux autres points
      
      if (grepl(" is between ", ligne, fixed = TRUE)) {
        
        elements <- strsplit(ligne, " is between ", fixed = TRUE)[[1]]
        
        point_arrivee <- trimws(elements[1])
        
        parties <- strsplit(elements[2], " and ", fixed = TRUE)[[1]]
        
        extremite_1 <- trimws(parties[1])
        extremite_2 <- trimws(parties[2])
        
        if (extremite_1 %in% coordonnees$nom &&
            extremite_2 %in% coordonnees$nom &&
            !(point_arrivee %in% coordonnees$nom)) {
          
          p1 <- coordonnees[
            coordonnees$nom == extremite_1, ]
          
          p2 <- coordonnees[
            coordonnees$nom == extremite_2, ]
          
          coordonnees <- rbind(
            coordonnees,
            data.frame(
              nom = point_arrivee,
              x = (p1$x + p2$x) / 2,
              y = (p1$y + p2$y) / 2
            )
          )
          
          nouveau_point <- TRUE
        }
      }
    }
  }
  
  return(coordonnees[coordonnees$nom == "SHOVEL", ])
}



calcul_p1(test_1)
calcul_p1(partie1)
