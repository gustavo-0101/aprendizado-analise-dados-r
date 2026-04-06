# Estudo de Caso em R
# - O estudo de caso simula problemas reais de ciência de dados.
# - Um problema comum é transformar dados não estruturados, como textos e PDFs,
#   em uma base que possa ser analisada.
# - No pré-processamento de texto, removemos ruídos como pontuação, números,
#   espaços extras e stopwords.
# - Depois disso, é possível calcular a frequência das palavras e gerar visualizações
#   como nuvem de palavras e gráfico de barras.
# - Outro problema comum é receber uma base desconhecida e precisar entendê-la.
# - Para isso, faz-se análise exploratória:
#   - estrutura da base
#   - dimensão e tipos de dados
#   - estatística descritiva
#   - distribuição das classes
#   - desvio padrão
#   - assimetria
#   - correlação entre variáveis
#   - gráficos como histograma, densidade, boxplot e matriz de correlação
# - A análise exploratória ajuda a entender o que a base contém e quais informações
#   podem ser extraídas dela.

# =========================================================
# SCRIPT: Estudo de Caso em R
# Unidade 6 - Texto não estruturado + análise exploratória
# =========================================================

# ---------------------------------------------------------
# 1) INSTALAÇÃO E CARREGAMENTO DE PACOTES
# ---------------------------------------------------------
# Execute apenas se necessário:
# install.packages("dplyr")
# install.packages("stringr")
# install.packages("tm")
# install.packages("wordcloud")
# install.packages("RColorBrewer")
# install.packages("ggplot2")
# install.packages("e1071")
# install.packages("corrplot")
# install.packages("mlbench")

library(dplyr)
library(stringr)
library(tm)
library(wordcloud)
library(RColorBrewer)
library(ggplot2)
library(e1071)
library(corrplot)
library(mlbench)

# =========================================================
# PARTE 1 - TRABALHANDO COM DADOS NÃO ESTRUTURADOS (TEXTO)
# =========================================================

# ---------------------------------------------------------
# 2) CRIANDO UM TEXTO DE EXEMPLO
# ---------------------------------------------------------
texto <- c(
  "A desigualdade social no Brasil afeta renda, educação e saúde.",
  "A população enfrenta problemas de saneamento básico e acesso a recursos.",
  "Educação e renda são temas importantes no estudo das desigualdades.",
  "Saúde pública e desigualdade aparecem com frequência em relatórios sociais."
)

# Juntando tudo em uma string só
texto_unico <- paste(texto, collapse = "\n")
cat(texto_unico)

# ---------------------------------------------------------
# 3) SEPARANDO O TEXTO EM LINHAS E MONTANDO UM DATA FRAME
# ---------------------------------------------------------
linhas <- str_split(texto_unico, "\n")[[1]]

df_texto <- data.frame(
  linha = linhas,
  stringsAsFactors = FALSE
)

df_texto <- df_texto %>%
  filter(linha != "")

print(df_texto)

# ---------------------------------------------------------
# 4) PRÉ-PROCESSAMENTO DE TEXTO
# ---------------------------------------------------------
# Criando o corpus
corpus <- VCorpus(VectorSource(df_texto$linha))

# Limpeza do texto
corpus <- tm_map(corpus, content_transformer(tolower))      # minúsculas
corpus <- tm_map(corpus, removePunctuation)                 # remove pontuação
corpus <- tm_map(corpus, removeNumbers)                     # remove números
corpus <- tm_map(corpus, removeWords, stopwords("portuguese")) # remove stopwords
corpus <- tm_map(corpus, stripWhitespace)                   # remove espaços extras

# Visualizar texto tratado
inspect(corpus)

# ---------------------------------------------------------
# 5) MATRIZ DE FREQUÊNCIA DAS PALAVRAS
# ---------------------------------------------------------
tdm <- TermDocumentMatrix(corpus)
m <- as.matrix(tdm)

frequencia <- sort(rowSums(m), decreasing = TRUE)

df_freq <- data.frame(
  palavra = names(frequencia),
  frequencia = frequencia,
  row.names = NULL
)

print(df_freq)

# ---------------------------------------------------------
# 6) NUVEM DE PALAVRAS
# ---------------------------------------------------------
wordcloud(
  words = df_freq$palavra,
  freq = df_freq$frequencia,
  min.freq = 1,
  random.order = FALSE,
  colors = brewer.pal(8, "Dark2")
)

# ---------------------------------------------------------
# 7) GRÁFICO DE BARRAS DAS PALAVRAS MAIS FREQUENTES
# ---------------------------------------------------------
top10 <- df_freq %>%
  slice_head(n = 10)

ggplot(top10, aes(x = reorder(palavra, frequencia), y = frequencia, fill = palavra)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "10 palavras mais frequentes",
    x = "Palavra",
    y = "Frequência"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# =========================================================
# PARTE 2 - ANÁLISE EXPLORATÓRIA DE DADOS
# =========================================================

# ---------------------------------------------------------
# 8) CARREGANDO BASE DE EXEMPLO
# ---------------------------------------------------------
data(PimaIndiansDiabetes)

# ---------------------------------------------------------
# 9) CONHECENDO A ESTRUTURA DA BASE
# ---------------------------------------------------------
head(PimaIndiansDiabetes, n = 3)
dim(PimaIndiansDiabetes)
sapply(PimaIndiansDiabetes, class)
str(PimaIndiansDiabetes)

# ---------------------------------------------------------
# 10) ESTATÍSTICA DESCRITIVA
# ---------------------------------------------------------
summary(PimaIndiansDiabetes)

# ---------------------------------------------------------
# 11) DISTRIBUIÇÃO DAS CLASSES
# ---------------------------------------------------------
dist_classes <- prop.table(table(PimaIndiansDiabetes$diabetes)) * 100
print(dist_classes)

# ---------------------------------------------------------
# 12) DESVIO PADRÃO DAS VARIÁVEIS NUMÉRICAS
# ---------------------------------------------------------
desvios <- sapply(PimaIndiansDiabetes[, 1:8], sd)
print(desvios)

# ---------------------------------------------------------
# 13) ASSIMETRIA DAS VARIÁVEIS
# ---------------------------------------------------------
assimetria <- apply(PimaIndiansDiabetes[, 1:8], 2, skewness)
print(assimetria)

# ---------------------------------------------------------
# 14) CORRELAÇÃO ENTRE VARIÁVEIS NUMÉRICAS
# ---------------------------------------------------------
matriz_cor <- cor(PimaIndiansDiabetes[, 1:8])
print(matriz_cor)

corrplot(matriz_cor, method = "color", type = "upper", tl.col = "black")

# ---------------------------------------------------------
# 15) HISTOGRAMAS DAS VARIÁVEIS
# ---------------------------------------------------------
par(mfrow = c(2, 4))
for (i in 1:8) {
  hist(
    PimaIndiansDiabetes[, i],
    main = names(PimaIndiansDiabetes)[i],
    col = "lightblue",
    xlab = names(PimaIndiansDiabetes)[i]
  )
}
par(mfrow = c(1, 1))

# ---------------------------------------------------------
# 16) GRÁFICOS DE DENSIDADE
# ---------------------------------------------------------
par(mfrow = c(2, 4))
for (i in 1:8) {
  plot(
    density(PimaIndiansDiabetes[, i]),
    main = paste("Densidade -", names(PimaIndiansDiabetes)[i]),
    col = "blue",
    lwd = 2
  )
}
par(mfrow = c(1, 1))

# ---------------------------------------------------------
# 17) BOXPLOTS DAS VARIÁVEIS
# ---------------------------------------------------------
par(mfrow = c(2, 4))
for (i in 1:8) {
  boxplot(
    PimaIndiansDiabetes[, i],
    main = names(PimaIndiansDiabetes)[i],
    col = "lightgreen"
  )
}
par(mfrow = c(1, 1))

# ---------------------------------------------------------
# 18) VISUALIZAÇÕES COM GGPLOT2
# ---------------------------------------------------------

# Histograma de glucose
ggplot(PimaIndiansDiabetes, aes(x = glucose)) +
  geom_histogram(bins = 20, fill = "steelblue", color = "black") +
  labs(
    title = "Histograma da Glicose",
    x = "Glucose",
    y = "Frequência"
  ) +
  theme_minimal()

# Boxplot de glucose por classe de diabetes
ggplot(PimaIndiansDiabetes, aes(x = diabetes, y = glucose, fill = diabetes)) +
  geom_boxplot() +
  labs(
    title = "Glicose por classe de diabetes",
    x = "Diabetes",
    y = "Glucose"
  ) +
  theme_minimal()

# Dispersão entre idade e número de gravidezes
ggplot(PimaIndiansDiabetes, aes(x = age, y = pregnant, color = diabetes)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Idade x Número de Gravidezes",
    x = "Idade",
    y = "Gravidezes"
  ) +
  theme_minimal()

# ---------------------------------------------------------
# 19) EXEMPLO FINAL RESUMIDO DE ANÁLISE
# ---------------------------------------------------------
cat("Dimensão da base:\n")
print(dim(PimaIndiansDiabetes))

cat("\nTipos de dados:\n")
print(sapply(PimaIndiansDiabetes, class))

cat("\nDistribuição das classes (%):\n")
print(round(prop.table(table(PimaIndiansDiabetes$diabetes)) * 100, 2))

cat("\nDesvio padrão:\n")
print(round(desvios, 2))

cat("\nAssimetria:\n")
print(round(assimetria, 2))

cat("\nCorrelação entre age e pregnant:\n")
print(round(cor(PimaIndiansDiabetes$age, PimaIndiansDiabetes$pregnant), 2))

# ---------------------------------------------------------
# FIM DO SCRIPT
# ---------------------------------------------------------