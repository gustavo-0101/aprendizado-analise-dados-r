#É OS VETOOOR

diaSemana <- c(1,2,3,4,5,6,7)

is.vector(diaSemana)

nomeSemana <- c("DOMINGO","SEGUNDA","TERÇA","QUARTA","QUINTA","SEXTA","SÁBADO")

names(diaSemana) <- nomeSemana

diaSemana

nomes <- c("CAIO","GIOVANA")

nomes[length(nomes)+1] <- "JÚLIA"

nomes[length(nomes)+1] <- "FULANO"

nomes <- nomes[-4]

#FUNÇÕES

soma <- function(v1, v2){
  resul <- v1 + v2
  return(resul)
}

soma(2, 4)


