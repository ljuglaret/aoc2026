test_1 <- readLines("j6/texte_test1.txt")
partie1 <- readLines("j6/texte_enonce1.txt")
# partie2 <- readLines("j2/texte_enonce2")


# c => fonction combine
# Map(c,6,c(9,8))
# [[1]]
# [1] 6 9
# 
# [[2]]
# [1] 6 8

calcul_p1 <- function(programme) {
  
  arretes<-strsplit(programme,"[-,]") |> 
    lapply(\(x) Map(c, as.integer(x[1]), as.integer(x[-1]))) |> 
    unlist(recursive = FALSE)
  degres <- arretes |> unlist() |> table()
  
  #tant que le nombre de sommets de degré 4 est supérieur à 1 : 
   
  while(length (degres[degres ==4 ])  > 1) {
    
    # supprimer les arretes dont le degré est 2 ou 3
    contour_exterieur <- names(degres[degres %in% c(2,3)]) 
    arretes <- Filter(\(x) !any(x %in% contour_exterieur),arretes)
    
    # recalculer les nouveaux degrés
    # représentation choisie : tableau de correspondance sommet -> degré
    # donc names(degrets) désigne les sommets
    degres <- arretes |> unlist() |> table()
  }
  # retourner l'unique sommet de degré 4
  
  sommet <- names(degres[degres == 4])
 
  return(sommet)
  
}

calcul_p1(test_1) == 6


calcul_p1(partie1)
# 
# calcul_p2 <- function() {
#   
#   return(0)
# }
# 
# calcul_p2(partie2)