# Visualização de Dados em R
# - Gráficos ajudam a comunicar informações de forma clara e intuitiva.
# - A escolha do gráfico depende do tipo de dado e do objetivo da análise.
# - Principais gráficos:
#   - linhas: evolução temporal
#   - pontos: relação entre variáveis
#   - boxplot: distribuição e comparação entre grupos
#   - barras: comparação entre categorias
#   - pizza: proporção entre categorias
#   - histograma: distribuição de frequência
# - Em R, gráficos podem ser feitos com funções nativas (R base) e com ggplot2.
# - Funções importantes no R base: plot(), lines(), hist(), boxplot(), barplot(), pie()
# - No ggplot2, os gráficos são construídos em camadas:
#   ggplot() + aes() + geom_*
# - O ggplot2 facilita personalização, legendas, títulos e separação por grupos.

# =========================================================
# SCRIPT: Visualização de Dados em R
# Unidade 5 - Gráficos com R base e ggplot2
# =========================================================

# ---------------------------------------------------------
# 1) INSTALAÇÃO E CARREGAMENTO DE PACOTES
# ---------------------------------------------------------
# Execute apenas se necessário:
# install.packages("ggplot2")
# install.packages("dplyr")

library(ggplot2)
library(dplyr)

# ---------------------------------------------------------
# 2) CARREGANDO BASE DE EXEMPLO
# ---------------------------------------------------------
# A base iris já vem no R
data(iris)

# Visualizar primeiras linhas
head(iris)
str(iris)

# =========================================================
# PARTE 1 - GRÁFICOS COM R BASE
# =========================================================

# ---------------------------------------------------------
# 3) GRÁFICO DE PONTOS (DISPERSÃO) - plot()
# ---------------------------------------------------------
plot(
  iris$Sepal.Length, iris$Sepal.Width,
  main = "Dispersão - Sépala",
  xlab = "Comprimento da Sépala",
  ylab = "Largura da Sépala",
  col = "blue",
  pch = 19
)

# Gráfico de pontos com cores por espécie
plot(
  iris$Petal.Length, iris$Petal.Width,
  main = "Pétalas da Iris por Espécie",
  xlab = "Comprimento da Pétala",
  ylab = "Largura da Pétala",
  col = as.numeric(iris$Species),
  pch = 19
)

legend(
  "topleft",
  legend = levels(iris$Species),
  col = 1:3,
  pch = 19
)

# ---------------------------------------------------------
# 4) GRÁFICO DE LINHAS - plot() + lines()
# ---------------------------------------------------------
x <- 0:20
senx <- sin(x)
cosx <- cos(x)

plot(
  x, senx,
  type = "l",
  main = "Seno e Cosseno",
  xlab = "x",
  ylab = "Valor",
  col = "blue",
  lwd = 2
)

lines(x, cosx, col = "red", lwd = 2)

legend(
  "topright",
  legend = c("sen(x)", "cos(x)"),
  col = c("blue", "red"),
  lty = 1,
  lwd = 2
)

# ---------------------------------------------------------
# 5) HISTOGRAMA - hist()
# ---------------------------------------------------------
hist(
  iris$Sepal.Length,
  col = "orange",
  main = "Histograma do Comprimento da Sépala",
  xlab = "Comprimento",
  ylab = "Frequência"
)

# Vários histogramas de uma vez
par(mfrow = c(2, 2))
for (i in 1:4) {
  hist(iris[, i], main = names(iris)[i], col = "lightgray")
}
par(mfrow = c(1, 1))  # volta ao normal

# ---------------------------------------------------------
# 6) BOXPLOT - boxplot()
# ---------------------------------------------------------
boxplot(
  iris[, 1:4],
  col = c("lightblue", "pink", "lightgreen", "lightyellow"),
  main = "Boxplot das Variáveis Numéricas da Iris"
)

# Boxplot por espécie
boxplot(
  Sepal.Length ~ Species,
  data = iris,
  col = c("lightblue", "pink", "lightgreen"),
  main = "Comprimento da Sépala por Espécie",
  xlab = "Espécie",
  ylab = "Sepal.Length"
)

# ---------------------------------------------------------
# 7) GRÁFICO DE BARRAS - barplot()
# ---------------------------------------------------------
contagem <- table(iris$Species)
df_contagem <- data.frame(contagem)

barplot(
  df_contagem$Freq,
  names.arg = df_contagem$Var1,
  main = "Quantidade por Espécie",
  col = c("skyblue", "tomato", "palegreen"),
  ylab = "Frequência"
)

# ---------------------------------------------------------
# 8) GRÁFICO DE PIZZA - pie()
# ---------------------------------------------------------
porcent <- round(contagem / sum(contagem) * 100, 2)
rotulos <- paste(names(contagem), "(", porcent, "%)", sep = "")

pie(
  contagem,
  labels = rotulos,
  main = "Distribuição das Espécies da Iris",
  col = c("skyblue", "tomato", "palegreen")
)

# =========================================================
# PARTE 2 - GRÁFICOS COM GGPLOT2
# =========================================================

# ---------------------------------------------------------
# 9) GRÁFICO DE PONTOS - ggplot2
# ---------------------------------------------------------
ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width)) +
  geom_point()

# Com cores por espécie
ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width, colour = Species)) +
  geom_point(size = 2) +
  xlab("Comprimento da Sépala") +
  ylab("Largura da Sépala") +
  ggtitle("Dispersão com ggplot2") +
  theme_minimal()

# Com cores e formas por espécie
ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width, colour = Species, shape = Species)) +
  geom_point(size = 2.5) +
  xlab("Comprimento da Sépala") +
  ylab("Largura da Sépala") +
  ggtitle("Sépala da Iris por Espécie") +
  theme_minimal()

# ---------------------------------------------------------
# 10) GRÁFICO DE LINHAS - ggplot2
# ---------------------------------------------------------
df_linhas <- data.frame(
  x = c(x, x),
  valor = c(senx, cosx),
  funcao = c(rep("sen(x)", length(x)), rep("cos(x)", length(x)))
)

ggplot(df_linhas, aes(x = x, y = valor, colour = funcao)) +
  geom_line(aes(linetype = funcao), linewidth = 1) +
  geom_point(aes(shape = funcao), size = 2) +
  xlab("x") +
  ylab("Valor") +
  ggtitle("Seno e Cosseno com ggplot2") +
  theme_minimal()

# ---------------------------------------------------------
# 11) HISTOGRAMA - ggplot2
# ---------------------------------------------------------
ggplot(iris, aes(x = Petal.Width)) +
  geom_histogram(bins = 20) +
  labs(
    title = "Histograma da Largura da Pétala",
    x = "Petal.Width",
    y = "Frequência"
  ) +
  theme_minimal()

# Histograma separado por espécie
ggplot(iris, aes(x = Petal.Width)) +
  geom_histogram(bins = 15) +
  labs(
    title = "Histograma por Espécie",
    x = "Largura da Pétala",
    y = "Frequência"
  ) +
  facet_grid(~ Species) +
  theme_minimal()

# ---------------------------------------------------------
# 12) BOXPLOT - ggplot2
# ---------------------------------------------------------
ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
  geom_boxplot() +
  labs(
    title = "Boxplot do Comprimento da Sépala por Espécie",
    x = "Espécie",
    y = "Sepal.Length"
  ) +
  theme_minimal()

# ---------------------------------------------------------
# 13) GRÁFICO DE BARRAS - ggplot2
# ---------------------------------------------------------
ggplot(df_contagem, aes(x = Var1, y = Freq, fill = Var1)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Quantidade de Flores por Espécie",
    x = "Espécie",
    y = "Frequência"
  ) +
  theme_minimal()

# ---------------------------------------------------------
# 14) "GRÁFICO DE PIZZA" NO GGPLOT2
# ---------------------------------------------------------
ggplot(df_contagem, aes(x = "", y = Freq, fill = Var1)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  labs(
    title = "Pizza das Espécies"
  ) +
  theme_void()

# =========================================================
# PARTE 3 - EXEMPLO FINAL COM BASE CRIADA NO SCRIPT
# =========================================================

alunos <- data.frame(
  nome = c("Ana", "Bruno", "Carlos", "Daniela", "Eduarda", "Felipe"),
  turma = c("A", "A", "B", "B", "A", "B"),
  nota = c(8.0, 6.5, 7.2, 9.1, 5.9, 8.4),
  faltas = c(2, 6, 3, 1, 8, 2)
)

# Barras: média da nota por turma
resumo_turma <- alunos %>%
  group_by(turma) %>%
  summarise(media_nota = mean(nota))

ggplot(resumo_turma, aes(x = turma, y = media_nota, fill = turma)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Média de Nota por Turma",
    x = "Turma",
    y = "Média"
  ) +
  theme_minimal()

# Dispersão: nota x faltas
ggplot(alunos, aes(x = faltas, y = nota, colour = turma)) +
  geom_point(size = 3) +
  labs(
    title = "Relação entre Faltas e Nota",
    x = "Faltas",
    y = "Nota"
  ) +
  theme_minimal()

# Boxplot: nota por turma
ggplot(alunos, aes(x = turma, y = nota, fill = turma)) +
  geom_boxplot() +
  labs(
    title = "Distribuição das Notas por Turma",
    x = "Turma",
    y = "Nota"
  ) +
  theme_minimal()

# ---------------------------------------------------------
# FIM DO SCRIPT
# ---------------------------------------------------------