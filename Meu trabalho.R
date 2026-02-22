library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(psych)

#dados --------------------------------------------

dados <- read_excel("ESTATÍSTICA/8º Período/ANÁLISE MULTIVARIADA II/Qualidade_do_vinho_tinto.xlsx")
#View(dados)


#removendo a coluna qualidade --------------------------------------------
dados = dados[, -12]

#trasnformando em numerico --------------------------------------------
dados = as.data.frame(lapply(dados, function(x) as.numeric(as.character(x))))


#correlação das variaveis e grafico --------------------------------------------

correlacao = cor(dados,use = "complete.obs")

cor_long <- as.data.frame(correlacao)
cor_long$var1 <- rownames(cor_long)
cor_long <- cor_long |>
  tidyr::pivot_longer(
    cols = -var1,
    names_to = "var2",
    values_to = "cor"
  )



ggplot(cor_long, aes(var1, var2, fill = cor)) +
  geom_tile(color = "black") +
  geom_text(aes(label = round(cor, 2)), size = 3) +
  scale_fill_gradient2(
    low = "orange",
    mid = "lightgray",
    high = "green",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#Teste de Esfericidade de Bartlett --------------------------------------------


cortest.bartlett(
  cor(dados, use = "complete.obs"),
  n = nrow(dados)
)
# tem alta correlação

#testando o KMO

KMO(cor(dados))


#removendo colunas com KMO abaixo de 0.5
dados = dados[, -11]
dados = dados[, -7]
dados = dados[, -2]

#View(dados)


#testando novamente o KMO

KMO(cor(dados))



#correlação das variaveis e grafico --------------------------------------------
correlacao = cor(dados,use = "complete.obs")

cor_long <- as.data.frame(correlacao)
cor_long$var1 <- rownames(cor_long)
cor_long <- cor_long |>
  tidyr::pivot_longer(
    cols = -var1,
    names_to = "var2",
    values_to = "cor"
  )



ggplot(cor_long, aes(var1, var2, fill = cor)) +
  geom_tile(color = "black") +
  geom_text(aes(label = round(cor, 2)), size = 3) +
  scale_fill_gradient2(
    low = "orange",
    mid = "lightgray",
    high = "green",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))




#decidir o número de fatores

fa.parallel(
  dados,
  fa = "fa",
  fm = "ml"
)


#Extração dos fatores

fa_vinho <- fa(
  dados,
  nfactors = 4,
  rotate = "none",
  fm = "ml"
)

fa_vinho


# Rotação fatorial

fa_vinho_rot <- fa(
  dados,
  nfactors = 4,
  rotate = "varimax",
  fm = "ml"
)

fa_vinho_rot


print(fa_vinho_rot$loadings, cutoff = 0.4)



fa_vinho_rot$Vaccounted


fa.sort(fa_vinho_rot)
