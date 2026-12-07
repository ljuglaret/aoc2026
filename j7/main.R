
test_1 <- readLines("j7/texte_test1.txt")
partie1 <- readLines("j7/texte_enonce1.txt")

# Calcul p1 ----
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



# calcul p2 ---- 

#A is at 10379,13888 =>
  # xA = 10379 ; yA=13888 . 
  # Donc   
      # nom1 = A,
      # nom2 = ' ',
      # nom3 = ' ',
      # coeff1 = 1,
      # coeff2 = 0,
      # coeff3 = 0,
      # bx = 10379,
      # by = 13888



# G is +5,-2 from H
  # xG - xH = 5
  # yG - yH = -2
  # nom1 = G
  # nom2 = H
  # nom3 = ""
  # coeff1 = 1
  # coeff2 = -1
  # coeff3 = 0
  # bx = 5
  # by = -2


#D is between F and C
  # 2xD−xF−xC=0
  # 2yD−yF−yC=0
  # Donc   
  # nom1 = D,
  # nom2 = F,
  # nom3 = C,
  # coeff1 = 2,
  # coeff2 = -1,
  # coeff3 = -1,
  # bx = 0,
  # by = 0
  


construire_equations <- function(programme) {
  
  equations <- data.frame(
    nom1 = character(),
    nom2 = character(),
    nom3 = character(),
    coeff1 = numeric(),
    coeff2 = numeric(),
    coeff3 = numeric(),
    bx = numeric(),
    by = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (ligne in programme) {
    
    if (grepl(" is at ", ligne, fixed = TRUE)) {
      
      elements <- strsplit(ligne, " is at ", fixed = TRUE)[[1]]
      
      nom <- trimws(elements[1])
      
      valeurs <- as.numeric(
        strsplit(elements[2], ",", fixed = TRUE)[[1]]
      )
      
      nouvelle_equation <- data.frame(
        nom1 = nom,
        nom2 = "",
        nom3 = "",
        coeff1 = 1,
        coeff2 = 0,
        coeff3 = 0,
        bx = valeurs[1],
        by = valeurs[2]
      )
      
      equations <- rbind(equations, nouvelle_equation)
    }
    
    
    if (grepl(" from ", ligne, fixed = TRUE)) {
      
      elements <- strsplit(ligne, " is ", fixed = TRUE)[[1]]
      
      point_arrivee <- trimws(elements[1])
      
      parties <- strsplit(elements[2], " from ", fixed = TRUE)[[1]]
      
      delta <- as.numeric(
        strsplit(parties[1], ",", fixed = TRUE)[[1]]
      )
      
      point_depart <- trimws(parties[2])
      
      nouvelle_equation <- data.frame(
        nom1 = point_arrivee,
        nom2 = point_depart,
        nom3 = "",
        coeff1 = 1,
        coeff2 = -1,
        coeff3 = 0,
        bx = delta[1],
        by = delta[2]
      )
      
      equations <- rbind(equations, nouvelle_equation)
    }
    
    
    if (grepl(" is between ", ligne, fixed = TRUE)) {
      
      elements <- strsplit(ligne, " is between ", fixed = TRUE)[[1]]
      
      point_arrivee <- trimws(elements[1])
      
      parties <- strsplit(elements[2], " and ", fixed = TRUE)[[1]]
      
      extremite_1 <- trimws(parties[1])
      extremite_2 <- trimws(parties[2])
      
      nouvelle_equation <- data.frame(
        nom1 = point_arrivee,
        nom2 = extremite_1,
        nom3 = extremite_2,
        coeff1 = 2,
        coeff2 = -1,
        coeff3 = -1,
        bx = 0,
        by = 0
      )
      
      equations <- rbind(equations, nouvelle_equation)
    }
  }
  
  return(equations)
}


construire_matrice <- function(equations) {
  
  X <- unique(c(
    equations$nom1,
    equations$nom2,
    equations$nom3
  ))
  
  X <- X[X != ""]
  
  A <- matrix(
    0,
    nrow = nrow(equations),
    ncol = length(X),
    dimnames = list(NULL, X)
  )
  
  for (i in 1:nrow(equations)) {
    
    A[i, equations$nom1[i]] <- A[i, equations$nom1[i]] + equations$coeff1[i]
    
    if (equations$nom2[i] != "") {
      A[i, equations$nom2[i]] <- A[i, equations$nom2[i]] + equations$coeff2[i]
    }
    
    if (equations$nom3[i] != "") {
      A[i, equations$nom3[i]] <- A[i, equations$nom3[i]] + equations$coeff3[i]
    }
  }
  
  b <- cbind(
    x = equations$bx,
    y = equations$by
  )
  
  return(list(
    A = A,
    b = b,
    X = X
  ))
}


calcul_p2 <- function(programme) {
  
  equations <- construire_equations(programme)
  
  systeme <- construire_matrice(equations)
  
  solution <- qr.solve(
    systeme$A,
    systeme$b
  )
  
  coordonnees <- data.frame(
    X = systeme$X,
    x = solution[, 1],
    y = solution[, 2]
  )
  
  return(coordonnees)
}



coordonnees_p2 <- calcul_p2(partie1)

coordonnees_p2[coordonnees_p2$X == "X", ]
