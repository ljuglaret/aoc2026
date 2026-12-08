
test_1 <- readLines("j8/texte_test1.txt")
partie1 <- readLines("j8/texte_enonce1.txt")

# Calcul p1 ----
calcul_p1 <- function(programme) {
  
  # Etape 1 - récupérer les données de l'énoncé
  
  enonce <- data.frame(
    texte = character(),
    debut_mdp = integer(),
    longueur_mdp = integer()
    
  )
  texte <- ""
  debut_mdp <- 0
  longueur_mdp <- 0
  
  for (ligne in programme) {
    if (grepl("Seed: ", ligne, fixed = TRUE)) {
      elements <- strsplit(ligne, "Seed: ", fixed = TRUE)[[1]]
      texte <- trimws(elements[2])
    }
    
    else if (grepl("Password start: ", ligne, fixed = TRUE)) {
      elements <- strsplit(ligne, "Password start: ", fixed = TRUE)[[1]]
      debut_mdp <- trimws(elements[2]) |> as.integer()
    }
    
    else if  (grepl("Password length: ", ligne, fixed = TRUE)) {
      elements <- strsplit(ligne, "Password length: ", fixed = TRUE)[[1]]
      longueur_mdp <- trimws(elements[2]) |> as.integer()
    }
    
    enonce <- data.frame(
      texte = texte,
      debut_mdp = debut_mdp,
      longueur_mdp = longueur_mdp
    )
  }
  
  # Etape 2 - appliquer algo
  
 mot_de_passe <- enonce$texte
 i <- 1
 while (nchar(mot_de_passe) <= longueur_mdp + debut_mdp  ) {
   debut <- i
   fin <- i+i - 1
   selection <- substr(mot_de_passe,debut,fin)
   inverse <- paste(rev(strsplit(selection, "")[[1]]),collapse = "")
   mot_de_passe <- paste0(mot_de_passe,inverse)
   i <- i + 1
 }
  
  return( substr(mot_de_passe,debut_mdp,debut_mdp+longueur_mdp-1))
}

# test
# calcul_p1(test_1)=="dceacbed"

calcul_p1(partie1)
