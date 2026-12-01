test <- scan("j1/texte_test.txt")
partie1 <- scan("j1/texte_enonce1")
partie2 <- scan("j1/texte_enonce2")

calcul_p1 <- function(x) {
  table(x) |>
    sort(decreasing = TRUE) |>
    head(3) |> 
    names() |> 
    as.numeric() |>
    prod()
}

calcul_p1(test) == 186276
calcul_p1(partie1)

calcul_p2 <- function(x) {
  table(x) |>
    sort(decreasing =  FALSE) |>
    head(3) |> 
    names() |> 
    as.numeric() |>
    prod()
}

calcul_p2(test) == 193050
calcul_p2(partie2)