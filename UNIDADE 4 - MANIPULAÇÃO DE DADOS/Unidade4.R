# =========================================================
# SCRIPT: Manipulação de Dados em R
# Baseado em conceitos de entrada e manipulação de dados
# =========================================================

# ---------------------------------------------------------
# 1) INSTALAÇÃO E CARREGAMENTO DE PACOTES
# ---------------------------------------------------------
# Execute apenas se ainda não tiver os pacotes instalados:
# install.packages("readr")
# install.packages("readxl")
# install.packages("dplyr")
# install.packages("tidyr")

library(readr)
library(readxl)
library(dplyr)
library(tidyr)

# ---------------------------------------------------------
# 2) DIRETÓRIO DE TRABALHO
# ---------------------------------------------------------
# Verifica o diretório atual
getwd()

# Para mudar o diretório de trabalho, descomente e ajuste:
# setwd("C:/Users/SeuUsuario/Documents/meu_projeto")

# ---------------------------------------------------------
# 3) ENTRADA DE DADOS
# ---------------------------------------------------------
# Exemplo 1: criando vetores manualmente
nomes <- c("Ana", "Maria", "Joana")
idades <- c(10, 5, 15)
cidades <- c("Gramado", "Canela", "Nova Petrópolis")

nomes
idades
cidades

# Exemplo 2: criando sequência
seq(1, 10, by = 1)

# ---------------------------------------------------------
# 4) CRIANDO UM DATA FRAME
# ---------------------------------------------------------
df_teste <- data.frame(
  id = c(1:3),
  nome = c("Ana", "Maria", "Joana"),
  idade = c(10, 5, 15),
  cidade = c("Gramado", "Canela", "Nova Petrópolis")
)

# Visualizar estrutura
class(df_teste)
str(df_teste)

# Visualizar conteúdo
print(df_teste)

# Em RStudio, também pode usar:
# View(df_teste)

# ---------------------------------------------------------
# 5) ACESSANDO DADOS DO DATA FRAME
# ---------------------------------------------------------
# Acessar uma coluna com $
df_teste$nome

# Acessar por linha e coluna
df_teste[1, 2]      # linha 1, coluna 2
df_teste[1:2, ]     # linhas 1 e 2, todas as colunas
df_teste[, 2:3]     # todas as linhas, colunas 2 e 3

# ---------------------------------------------------------
# 6) ADICIONANDO E REMOVENDO DADOS
# ---------------------------------------------------------
# Adicionar uma nova coluna com cbind()
df_teste <- cbind(df_teste, nota = c(8.5, 9.0, 7.5))
print(df_teste)

# Adicionar uma nova linha com rbind()
df_teste <- rbind(
  df_teste,
  data.frame(
    id = 4,
    nome = "Carlos",
    idade = 12,
    cidade = "Três Coroas",
    nota = 8.8
  )
)
print(df_teste)

# Remover a segunda linha
df_sem_linha2 <- df_teste[-2, ]
print(df_sem_linha2)

# ---------------------------------------------------------
# 7) EXEMPLO DE IMPORTAÇÃO DE ARQUIVOS
# ---------------------------------------------------------
# Para arquivos CSV/TXT com readr:
# dados_csv <- read_csv("dados.csv")
# dados_txt <- read_delim("dados.txt", delim = ";")

# Para arquivos Excel com readxl:
# dados_excel <- read_excel("dados.xlsx")

# Como exemplo executável sem depender de arquivos externos,
# vamos salvar e ler um CSV local temporário:

write_csv(df_teste, "exemplo_dados.csv")
dados_importados <- read_csv("exemplo_dados.csv", show_col_types = FALSE)

print(dados_importados)

# ---------------------------------------------------------
# 8) MANIPULAÇÃO DE DADOS COM DPLYR
# ---------------------------------------------------------

# select(): selecionar colunas
dados_select <- df_teste %>%
  select(nome, idade, nota)

print(dados_select)

# filter(): filtrar linhas
dados_filter <- df_teste %>%
  filter(idade > 10)

print(dados_filter)

# filter() com múltiplas condições
dados_filter2 <- df_teste %>%
  filter(cidade %in% c("Gramado", "Canela") & nota >= 8)

print(dados_filter2)

# mutate(): criar/modificar colunas
dados_mutate <- df_teste %>%
  mutate(
    aprovado = nota >= 7,
    faixa_etaria = ifelse(idade < 12, "Criança", "Pré-adolescente")
  )

print(dados_mutate)

# arrange(): ordenar dados
dados_arrange_cresc <- df_teste %>%
  arrange(nota)

print(dados_arrange_cresc)

dados_arrange_desc <- df_teste %>%
  arrange(desc(nota))

print(dados_arrange_desc)

# group_by() + summarise(): agrupar e resumir
dados_resumo <- dados_mutate %>%
  group_by(cidade) %>%
  summarise(
    quantidade = n(),
    media_idade = mean(idade),
    media_nota = mean(nota)
  )

print(dados_resumo)

# rename(): renomear colunas
dados_rename <- df_teste %>%
  rename(
    aluno = nome,
    anos = idade,
    municipio = cidade
  )

print(dados_rename)

# ---------------------------------------------------------
# 9) USANDO O OPERADOR %>%
# ---------------------------------------------------------
# Encadeando várias operações em sequência
resultado_final <- df_teste %>%
  filter(nota >= 8) %>%
  select(nome, cidade, nota) %>%
  arrange(desc(nota))

print(resultado_final)

# ---------------------------------------------------------
# 10) TIDYR - ORGANIZAÇÃO DE DADOS
# ---------------------------------------------------------
# Exemplo de base "larga"
dados_largos <- data.frame(
  nome = c("Ana", "Maria", "Joana"),
  prova1 = c(8, 7, 9),
  prova2 = c(9, 8, 10)
)

print(dados_largos)

# Converter para formato longo
dados_longos <- dados_largos %>%
  pivot_longer(
    cols = starts_with("prova"),
    names_to = "avaliacao",
    values_to = "nota"
  )

print(dados_longos)

# Converter de volta para formato largo
dados_largos_novamente <- dados_longos %>%
  pivot_wider(
    names_from = avaliacao,
    values_from = nota
  )

print(dados_largos_novamente)

# ---------------------------------------------------------
# 11) EXEMPLO FINAL COMPLETO
# ---------------------------------------------------------
# Criando uma base simples e fazendo uma análise rápida
alunos <- data.frame(
  nome = c("Ana", "Bruno", "Carlos", "Daniela", "Eduarda"),
  turma = c("A", "A", "B", "B", "A"),
  nota = c(8.0, 6.5, 7.2, 9.1, 5.9),
  faltas = c(2, 6, 3, 1, 8)
)

resultado_alunos <- alunos %>%
  mutate(
    aprovado = nota >= 7 & faltas <= 5
  ) %>%
  group_by(turma) %>%
  summarise(
    qtd_alunos = n(),
    media_nota = mean(nota),
    aprovados = sum(aprovado)
  ) %>%
  arrange(desc(media_nota))

print(resultado_alunos)

# ---------------------------------------------------------
# FIM DO SCRIPT
# ---------------------------------------------------------