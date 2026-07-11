library(readr)
library(tidyverse)
library(sidrar)
library(rbcb)
library(lubridate)
library(scales)
library(ggcorrplot)
library(GetBCBData)
library(modelsummary)
library(kDGLM)

desocupacao = get_sidra(
  x        = 6381,
  variable = 4099,     # Taxa de desocupação
  geo      = "Brazil",
  period   = "all"
) %>%
  select(data = `Trimestre Móvel (Código)`,
         taxa_desocupacao = Valor) %>%
  mutate(data = as.Date(paste0(substr(data, 1, 4), "-", substr(data, 5, 6), "-01")))

volume_venda = get_sidra(
  x         = 8880,
  variable  = 7169,    # Número-índice
  classific = "c11046",
  category  = list("c11046" = 56734),  # Volume de vendas
  geo       = "Brazil",
  period    = "all"
) %>%
  select(data = `Mês (Código)`,
         indice_venda = Valor) %>%
  mutate(data = as.Date(paste0(substr(data, 1, 4), "-", substr(data, 5, 6), "-01")))

bcb <- gbcbd_get_series(
  id = c(
    "Concessoes_Cartao"     = 20682,
    "Taxa de Inadimplência" = 21084
  ),
  first.date = "2012-01-01",
  last.date  = Sys.Date()
)

base <- volume_venda %>%
  inner_join(desocupacao,   by = "data")
bcb_wide <- bcb %>%
  select(data = ref.date, series.name, value) %>%
  pivot_wider(names_from = series.name, values_from = value) %>%
  rename(
    cartao     = Concessoes_Cartao
  )

base <- base %>%
  inner_join(bcb_wide, by = "data") %>%
  arrange(data)

base = base %>% 
  mutate(cartao = cartao/1000) %>%  # Milhões para bilhões
  rename("Data" = data,
         "Índice de Vendas - Varejo" = indice_venda,
         "Taxa de Desocupação" = taxa_desocupacao,
         "Concessão - Cartão de Crédito" = cartao)

tema_base <- theme_minimal(base_size = 25) +
  theme(
    axis.text.x  = element_text(angle = 45, hjust = 1),
    plot.title   = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey40"),
    panel.grid.minor = element_blank()
  )

escala_x <- scale_x_date(date_labels = "%Y", date_breaks = "1 years")

######

# Volume
ggplot(base, 
       aes(x = Data,
           y = `Índice de Vendas - Varejo`)) +
  geom_line(color = "black",
            linewidth = 0.8) +
  escala_x +
  labs(
    x        = NULL,
    y        = "Número-Índice (2022=100)"
  ) +
  tema_base

ggsave("indice_varejo.png", width = 9, height = 6)
graphics.off()

# Taxa de Desocupação
ggplot(base, 
       aes(x = Data,
           y = `Taxa de Desocupação`)) +
  geom_line(color = "#722F37",
            linewidth = 0.8) +
  escala_x +
  labs(
    x        = NULL,
    y        = "Porcentagem"
  ) +
  tema_base

ggsave("desocupacao.png", width = 9, height = 6)
graphics.off()

# inadimplência
ggplot(base, 
       aes(x = Data,
           y = `Taxa de Inadimplência`)) +
  geom_line(color = "darkgreen",
            linewidth = 0.8) +
  scale_y_continuous(n.breaks = 10) +
  escala_x +
  labs(
    x        = NULL,
    y        = "Porcentagem"
  ) +
  tema_base

ggsave("inadimplencia.png", width = 9, height = 6)
graphics.off()

# concessão de crédito
ggplot(base, 
       aes(x = Data,
           y = `Concessão - Cartão de Crédito`)) +
  geom_line(color = "darkblue",
            linewidth = 0.8) +
  scale_y_continuous(n.breaks = 10) +
  escala_x +
  labs(
    x        = NULL,
    y        = "Bilhões de Reais"
  ) +
  tema_base

ggsave("credito.png", width = 9, height = 6)
graphics.off()

base %>%
  select(-Data) %>% 
  cor() %>% 
  ggcorrplot(
    lab = TRUE,
    type = "lower",
    colors = c("#6D9EC1", "white", "#E46726"),
    lab_size = 10,           
    tl.cex = 20             
  ) +
  theme(
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 20)
  )

ggsave("corr.png", width = 9, height = 6)
graphics.off()

#### Modelagem ####

# Vou deixar de maio de 2025 até abril de 2026 como período para teste de previsão do modelo (12 meses).

base_treino = base %>% 
  filter(Data < "2025-05-01") |> 
  rename(data = "Data",
         indice_venda = "Índice de Vendas - Varejo",
         taxa_desocupacao = "Taxa de Desocupação",
         cartao = "Concessão - Cartão de Crédito",
         taxa_inadimplencia = "Taxa de Inadimplência")

# Base de Teste (para avaliação preditiva fora da amostra)
base_teste = base %>% 
  filter(Data >= "2025-05-01") |> 
  rename(data = "Data",
         indice_venda = "Índice de Vendas - Varejo",
         taxa_desocupacao = "Taxa de Desocupação",
         cartao = "Concessão - Cartão de Crédito",
         taxa_inadimplencia = "Taxa de Inadimplência")

################################################################################
#### PADRONIZAÇÃO APENAS DAS COVARIÁVEIS (Z-Score) ####
################################################################################

# Calculando média e desvio padrão das covariáveis APENAS da base de treino
media_cartao <- mean(base_treino$cartao, na.rm = TRUE)
sd_cartao <- sd(base_treino$cartao, na.rm = TRUE)

media_desocup <- mean(base_treino$taxa_desocupacao, na.rm = TRUE)
sd_desocup <- sd(base_treino$taxa_desocupacao, na.rm = TRUE)

media_inadimpl <- mean(base_treino$taxa_inadimplencia, na.rm = TRUE)
sd_inadimpl <- sd(base_treino$taxa_inadimplencia, na.rm = TRUE)

# Função para aplicar a padronização nas covariáveis
padronizar_cov <- function(df) {
  df$cartao <- (df$cartao - media_cartao) / sd_cartao
  df$taxa_desocupacao <- (df$taxa_desocupacao - media_desocup) / sd_desocup
  df$taxa_inadimplencia <- (df$taxa_inadimplencia - media_inadimpl) / sd_inadimpl
  return(df)
}

# Aplicando em ambas as bases
base_treino <- padronizar_cov(base_treino)
base_teste <- padronizar_cov(base_teste)


#### CÁLCULO DINÂMICO DO R1 ####

# Y NÃO foi padronizado, então R1 para nível, sazo e V usa a variância original de Y (9 * Var(Y))
sd_y <- sd(base_treino$indice_venda, na.rm = TRUE)
var_y <- var(base_treino$indice_venda, na.rm = TRUE)

R1_nivel <- (3 * sd_y)^2
R1_sazo <- (3 * sd_y)^2
R1_v_obs <- (3 * sd_y)^2

# Covariáveis FORAM padronizadas (var = 1), então o R1 delas é fixado em 3
R1_cartao <- 3^2
R1_desocup <- 3^2
R1_inadimpl <- 3^2

cat("Valores de R1 calculados:\n")
cat("Nível/Tendência/Sazo/V (escala Y):", R1_nivel, "\n")
cat("Regressoras (escala padronizada):", R1_cartao, "\n\n")

# Definindo as grades de descontos
desconto = seq(0.95, 0.99, 0.01)
desconto_sazo <- seq(0.95, 0.99, 0.01)
desconto_2 = c(0.99, 1)
desconto_reg = seq(0.95, 0.99, 0.01)
desconto_reg1 = seq(0.95, 0.99, 0.01)
desconto_reg2 = seq(0.95, 0.99, 0.01)


#### Modelagem - 1 ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2)

mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_sazo = grade$D_sazo[i]; D_v_obs = grade$D_v_obs[i]
  mod[[i]] = kdglm(family = Normal,
                   base_treino$indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     har(period = 12, order = 1, R1 = R1_sazo, D = D_sazo),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs))
  cat(".") 
}

extrair_metricas <- function(modelo) {
  texto <- paste(capture.output(summary(modelo)), collapse = "\n")
  match_loglik <- str_match(texto, "Log-likelihood\\s*:\\s*(-?\\d+\\.\\d+)")
  match_intscore <- str_match(texto, "Interval Score\\s*:\\s*(-?\\d+\\.\\d+)")
  data.frame(Log_Likelihood = as.numeric(match_loglik[1, 2]), Interval_Score = as.numeric(match_intscore[1, 2]))
}

tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_mod1 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_mod1$Modelo <- "Mod 1: Tend(2) + Sazo(1)"
obj_loglik_mod1 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_mod1 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_mod1$Modelo <- "Mod 1: Tend(2) + Sazo(1)"
obj_int_mod1 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem - 2 ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_sazo = grade$D_sazo[i]; D_v_obs = grade$D_v_obs[i]
  mod[[i]] = kdglm(family = Normal,
                   base_treino$indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     har(period = 12, order = 2, R1 = R1_sazo, D = D_sazo),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs))
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_mod2 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_mod2$Modelo <- "Mod 2: Tend(2) + Sazo(2)"
obj_loglik_mod2 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_mod2 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_mod2$Modelo <- "Mod 2: Tend(2) + Sazo(2)"
obj_int_mod2 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem - 3 ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_sazo = grade$D_sazo[i]; D_v_obs = grade$D_v_obs[i]
  mod[[i]] = kdglm(family = Normal,
                   base_treino$indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     har(period = 12, order = 3, R1 = R1_sazo, D = D_sazo),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs))
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_mod3 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_mod3$Modelo <- "Mod 3: Tend(2) + Sazo(3)"
obj_loglik_mod3 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_mod3 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_mod3$Modelo <- "Mod 3: Tend(2) + Sazo(3)"
obj_int_mod3 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem - 4 ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_sazo = grade$D_sazo[i]; D_v_obs = grade$D_v_obs[i]
  mod[[i]] = kdglm(family = Normal,
                   base_treino$indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     har(period = 12, order = 4, R1 = R1_sazo, D = D_sazo),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs))
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_mod4 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_mod4$Modelo <- "Mod 4: Tend(2) + Sazo(4)"
obj_loglik_mod4 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_mod4 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_mod4$Modelo <- "Mod 4: Tend(2) + Sazo(4)"
obj_int_mod4 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 1 ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2, D_reg = desconto_reg)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_sazo = grade$D_sazo[i]; D_v_obs = grade$D_v_obs[i]; D_reg = grade$D_reg[i]
  mod[[i]] = kdglm(family = Normal,
                   indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     har(period = 12, order = 1, R1 = R1_sazo, D = D_sazo) +
                     reg(cartao, name = "cartao", D = D_reg, R1 = R1_cartao),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs), data = base_treino)
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg1 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg1$Modelo <- "Reg 1: Tend(2) + Sazo(1) + Cartao"
obj_loglik_reg1 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg1 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg1$Modelo <- "Reg 1: Tend(2) + Sazo(1) + Cartao"
obj_int_reg1 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 5 (Sazo 4 + Cartao) ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2, D_reg = desconto_reg)

mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]
  D_sazo = grade$D_sazo[i]
  D_v_obs = grade$D_v_obs[i]
  D_reg = grade$D_reg[i]
  
  mod[[i]] = kdglm(
    family = Normal,
    indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
      har(period = 12, order = 4, R1 = R1_sazo, D = D_sazo) +
      reg(cartao, name = "cartao", D = D_reg, R1 = R1_cartao),
    V = ~ pol(D = D_v_obs, R1 = R1_v_obs),
    data = base_treino
  )
  cat(".") 
}

tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg5 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg5$Modelo <- "Reg 5: Tend(2) + Sazo(4) + Cartao"
obj_loglik_reg5 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg5 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg5$Modelo <- "Reg 5: Tend(2) + Sazo(4) + Cartao"
obj_int_reg5 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 6 (Sazo 4 + Desocup) ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2, D_reg = desconto_reg)

mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]
  D_sazo = grade$D_sazo[i]
  D_v_obs = grade$D_v_obs[i]
  D_reg = grade$D_reg[i]
  
  mod[[i]] = kdglm(
    family = Normal,
    indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
      har(period = 12, order = 4, R1 = R1_sazo, D = D_sazo) +
      reg(taxa_desocupacao, name = "desocupacao", D = D_reg, R1 = R1_desocup),
    V = ~ pol(D = D_v_obs, R1 = R1_v_obs),
    data = base_treino
  )
  cat(".") 
}

tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg6 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg6$Modelo <- "Reg 6: Tend(2) + Sazo(4) + Desocup"
obj_loglik_reg6 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg6 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg6$Modelo <- "Reg 6: Tend(2) + Sazo(4) + Desocup"
obj_int_reg6 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 7 (Sazo 4 + Inadimpl) ####

grade = expand.grid(D_nivel = desconto, D_sazo = desconto_sazo, D_v_obs = desconto_2, D_reg = desconto_reg)

mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]
  D_sazo = grade$D_sazo[i]
  D_v_obs = grade$D_v_obs[i]
  D_reg = grade$D_reg[i]
  
  mod[[i]] = kdglm(
    family = Normal,
    indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
      har(period = 12, order = 4, R1 = R1_sazo, D = D_sazo) +
      reg(taxa_inadimplencia, name = "inadimplencia", D = D_reg, R1 = R1_inadimpl),
    V = ~ pol(D = D_v_obs, R1 = R1_v_obs),
    data = base_treino
  )
  cat(".") 
}

tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg7 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg7$Modelo <- "Reg 7: Tend(2) + Sazo(4) + Inadimpl"
obj_loglik_reg7 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg7 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg7$Modelo <- "Reg 7: Tend(2) + Sazo(4) + Inadimpl"
obj_int_reg7 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 2 ####

grade = expand.grid(D_nivel = desconto, D_v_obs = desconto_2, D_reg = desconto_reg)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_v_obs = grade$D_v_obs[i]; D_reg = grade$D_reg[i]
  mod[[i]] = kdglm(family = Normal,
                   indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     reg(cartao, name = "cartao", D = D_reg, R1 = R1_cartao),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs), data = base_treino)
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg2 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg2$Modelo <- "Reg 2: Tend(2) + Cartao"
obj_loglik_reg2 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg2 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg2$Modelo <- "Reg 2: Tend(2) + Cartao"
obj_int_reg2 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 3 ####

grade = expand.grid(D_nivel = desconto, D_v_obs = desconto_2, D_reg1 = desconto_reg1, D_reg2 = desconto_reg2)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_v_obs = grade$D_v_obs[i]; D_reg1 = grade$D_reg1[i]; D_reg2 = grade$D_reg2[i]
  mod[[i]] = kdglm(family = Normal,
                   indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     reg(taxa_desocupacao, name = "desocupacao", D = D_reg2, R1 = R1_desocup) +
                     reg(cartao, name = "cartao", D = D_reg1, R1 = R1_cartao),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs), data = base_treino)
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg3 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg3$Modelo <- "Reg 3: Tend(2) + Desocup + Cartao"
obj_loglik_reg3 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg3 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg3$Modelo <- "Reg 3: Tend(2) + Desocup + Cartao"
obj_int_reg3 <- mod[[which.min(resultado_final$Interval_Score)]]


#### Modelagem com Regressora - 4 ####

grade = expand.grid(D_nivel = desconto, D_v_obs = desconto_2, D_reg1 = desconto_reg1, D_reg2 = desconto_reg2)
mod = list()
for(i in 1:nrow(grade)){
  D_nivel = grade$D_nivel[i]; D_v_obs = grade$D_v_obs[i]; D_reg1 = grade$D_reg1[i]; D_reg2 = grade$D_reg2[i]
  mod[[i]] = kdglm(family = Normal,
                   indice_venda ~ pol(order = 2, D = D_nivel, R1 = R1_nivel) +
                     reg(taxa_inadimplencia, name = "inadimplencia", D = D_reg2, R1 = R1_inadimpl) +
                     reg(cartao, name = "cartao", D = D_reg1, R1 = R1_cartao),
                   V = ~ pol(D = D_v_obs, R1 = R1_v_obs), data = base_treino)
  cat(".") 
}
tabela_resultados <- map_dfr(mod, extrair_metricas)
resultado_final <- cbind(grade, tabela_resultados)

melhor_loglik_reg4 <- resultado_final[which.max(resultado_final$Log_Likelihood),]
melhor_loglik_reg4$Modelo <- "Reg 4: Tend(2) + Inadimpl + Cartao"
obj_loglik_reg4 <- mod[[which.max(resultado_final$Log_Likelihood)]]

melhor_int_reg4 <- resultado_final[which.min(resultado_final$Interval_Score),]
melhor_int_reg4$Modelo <- "Reg 4: Tend(2) + Inadimpl + Cartao"
obj_int_reg4 <- mod[[which.min(resultado_final$Interval_Score)]]

#### AVALIAÇÃO PREDITIVA E TABELAS FINAIS ####

# Função para calcular o Interval Score
calc_int_score <- function(y_real, lower, upper, alpha = 0.05) {
  largura <- upper - lower
  penalidade_inf <- ifelse(y_real < lower, (2/alpha) * (lower - y_real), 0)
  penalidade_sup <- ifelse(y_real > upper, (2/alpha) * (y_real - upper), 0)
  int_score <- largura + penalidade_inf + penalidade_sup
  return(mean(int_score, na.rm = TRUE))
}

# Função para calcular a Log-Likelihood fora da amostra
calc_loglik_out <- function(y_real, y_pred, var_pred) {
  # Sum da log-densidade da normal
  ll <- dnorm(y_real, mean = y_pred, sd = sqrt(var_pred), log = TRUE)
  return(sum(ll, na.rm = TRUE))
}

# Função auxiliar para fazer a previsão e extrair média, variância e limites
fazer_previsao <- function(mod_obj, nome_mod, h, base_teste) {
  if (grepl("Reg 3", nome_mod)) {
    pred_out <- forecast(mod_obj, t = h, desocupacao.Covariate = base_teste$taxa_desocupacao, cartao.Covariate = base_teste$cartao)
  } else if (grepl("Reg 4", nome_mod)) {
    pred_out <- forecast(mod_obj, t = h, inadimplencia.Covariate = base_teste$taxa_inadimplencia, cartao.Covariate = base_teste$cartao)
  } else if (grepl("Reg 6", nome_mod)) {
    pred_out <- forecast(mod_obj, t = h, desocupacao.Covariate = base_teste$taxa_desocupacao)
  } else if (grepl("Reg 7", nome_mod)) {
    pred_out <- forecast(mod_obj, t = h, inadimplencia.Covariate = base_teste$taxa_inadimplencia)
  } else if (grepl("Reg", nome_mod)) {
    pred_out <- forecast(mod_obj, t = h, cartao.Covariate = base_teste$cartao)
  } else {
    pred_out <- forecast(mod_obj, t = h)
  }
  
  # Extraindo a média
  y_pred <- pred_out$forecast$Prediction
  
  # Extraindo a variância preditiva (Qt)
  # O nome do outcome muda dependendo se usou data= ou não
  nome_y <- ifelse(grepl("Reg", nome_mod), "indice_venda", "base_treino$indice_venda")
  
  # Extraindo a média
  y_pred <- pred_out$forecast$Prediction
  
  # Extraindo a variância preditiva (Qt)
  var_pred <- pred_out$outcomes[[nome_y]]$Qt[1,1,1:h]
  
  # Limites do intervalo de 95% de confiança
  lower <- pred_out[["forecast"]][["C.I.lower"]]
  upper <- pred_out[["forecast"]][["C.I.upper"]]
  
  return(data.frame(
    Prediction = y_pred,
    Var = var_pred,
    C.I.lower = lower,
    C.I.upper = upper
  ))
}

# Listas de data.frames
dfs_loglik <- list(melhor_loglik_mod1, melhor_loglik_mod2, melhor_loglik_mod3, melhor_loglik_mod4, 
                   melhor_loglik_reg1, melhor_loglik_reg5, melhor_loglik_reg6, melhor_loglik_reg7,
                   melhor_loglik_reg2, melhor_loglik_reg3, melhor_loglik_reg4)

dfs_int <- list(melhor_int_mod1, melhor_int_mod2, melhor_int_mod3, melhor_int_mod4, 
                melhor_int_reg1, melhor_int_reg5, melhor_int_reg6, melhor_int_reg7,
                melhor_int_reg2, melhor_int_reg3, melhor_int_reg4)

# Listas de objetos modelo
objs_loglik <- list(obj_loglik_mod1, obj_loglik_mod2, obj_loglik_mod3, obj_loglik_mod4, 
                    obj_loglik_reg1, obj_loglik_reg5, obj_loglik_reg6, obj_loglik_reg7,
                    obj_loglik_reg2, obj_loglik_reg3, obj_loglik_reg4)

objs_int <- list(obj_int_mod1, obj_int_mod2, obj_int_mod3, obj_int_mod4, 
                 obj_int_reg1, obj_int_reg5, obj_int_reg6, obj_int_reg7,
                 obj_int_reg2, obj_int_reg3, obj_int_reg4)


# --- Tabela 1: Melhores por Log-Likelihood ---
tabela_loglik_final <- bind_rows(dfs_loglik)

metricas_loglik <- data.frame()
for (i in 1:length(objs_loglik)) {
  nome_mod <- tabela_loglik_final$Modelo[i] 
  
  # Recebendo a previsão, variância e limites
  prev <- fazer_previsao(objs_loglik[[i]], nome_mod, nrow(base_teste), base_teste)
  
  # Calculando Log-Likelihood Out-of-Sample
  ll_out <- calc_loglik_out(base_teste$indice_venda, prev$Prediction, prev$Var)
  
  # Calculando Interval Score Out-of-Sample
  is_out <- calc_int_score(base_teste$indice_venda, prev$C.I.lower, prev$C.I.upper)
  
  metricas_loglik <- rbind(metricas_loglik, data.frame(Log_Lik_Out = ll_out, Int_Score_Out = is_out))
  cat(".")
}

tabela_loglik_final <- cbind(tabela_loglik_final, round(metricas_loglik, 4))
tabela_loglik_final <- tabela_loglik_final %>% arrange(desc(Log_Likelihood)) %>% select(Modelo, everything())


# --- Tabela 2: Melhores por Interval Score ---
tabela_int_final <- bind_rows(dfs_int)

metricas_int <- data.frame()
for (i in 1:length(objs_int)) {
  nome_mod <- tabela_int_final$Modelo[i] 
  
  # Recebendo a previsão, variância e limites
  prev <- fazer_previsao(objs_int[[i]], nome_mod, nrow(base_teste), base_teste)
  
  # Calculando Log-Likelihood Out-of-Sample
  ll_out <- calc_loglik_out(base_teste$indice_venda, prev$Prediction, prev$Var)
  
  # Calculando Interval Score Out-of-Sample
  is_out <- calc_int_score(base_teste$indice_venda, prev$C.I.lower, prev$C.I.upper)
  
  metricas_int <- rbind(metricas_int, data.frame(Log_Lik_Out = ll_out, Int_Score_Out = is_out))
  cat(".")
}

tabela_int_final <- cbind(tabela_int_final, round(metricas_int, 4))
tabela_int_final <- tabela_int_final %>% arrange(Interval_Score) %>% select(Modelo, everything())


# Imprimindo as duas tabelas
cat("\n\n==== TABELA FINAL: MELHORES MODELOS POR LOG-LIKELIHOOD (IN-SAMPLE) ====\n")
print(tabela_loglik_final)

cat("\n\n==== TABELA FINAL: MELHORES MODELOS POR INTERVAL SCORE (IN-SAMPLE) ====\n")
print(tabela_int_final)


#### Previsão do melhor modelo ####

plot(obj_int_mod4)

modelo_f = forecast(obj_loglik_mod4,
                    t = 12,
                    plot = "ggplot2")

df_previsao <- data.frame(
  Data = base_teste$data,
  Prediction = modelo_f$forecast$Prediction,
  C.I.lower = modelo_f$forecast$C.I.lower,
  C.I.upper = modelo_f$forecast$C.I.upper
)

df_estimacao = data.frame(
  Data = base_treino$data,
  Prediction = modelo_f$data$Prediction[-c((nrow(base)-12+1):nrow(base))],
  C.I.lower = modelo_f$data$C.I.lower[-c((nrow(base)-12+1):nrow(base))],
  C.I.upper = modelo_f$data$C.I.upper[-c((nrow(base)-12+1):nrow(base))]
)

ggplot() +
  # Highlight do período de previsão (fundo azul claro)
  # annotate("rect", 
  #          xmin = min(base_teste$data), 
  #          xmax = max(base_teste$data), 
  #          ymin = -Inf, ymax = Inf, 
  #          alpha = 0.15, fill = "#0072B2") +
  
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  geom_ribbon(data = df_previsao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "#0072B2", alpha = 0.3) +
  
  geom_ribbon(data = df_estimacao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "gray20", alpha = 0.3) +
  
  geom_line(data = df_estimacao, 
            aes(x = Data, y = Prediction), 
            color = "gray20", linewidth = 0.8) +
  
  # Linha da previsão FORA da amostra (Teste) - Azul forte
  geom_line(data = df_previsao, 
            aes(x = Data, y = Prediction), 
            color = "#0072B2", linewidth = 1.1) +
  
  # Pontos do histórico (Cinza)
  geom_point(data = base_treino, 
             aes(x = data, y = indice_venda), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Pontos reais do período de teste (Laranja - para destaque)
  geom_point(data = base_teste, 
             aes(x = data, y = indice_venda), 
             color = "#D55E00", size = 2.5) +
  
  # Estilo e Rótulos
  escala_x +
  labs(
    x        = NULL,
    y        = "Número-Índice (2022=100)"
  ) +
  tema_base

ggsave("previsao.png", width = 9, height = 6)
graphics.off()

#### Resíduos ####


# Calculando os resíduos (Real - Previsto)
df_res_treino <- data.frame(
  Data = base_treino$data,
  Residuo = base_treino$indice_venda - df_estimacao$Prediction
)

df_res_teste <- data.frame(
  Data = base_teste$data,
  Residuo = base_teste$indice_venda - df_previsao$Prediction
)

ggplot() +
  # Linha de referência no Zero
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 0.8) +
  
  # Linha vertical separando treino e teste
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  # Resíduos da base de TREINO (Linha e pontos cinzas)
  geom_line(data = df_res_treino,
            aes(x = Data, y = Residuo),
            color = "gray50", linewidth = 0.5, alpha = 0.7) +
  geom_point(data = df_res_treino, 
             aes(x = Data, y = Residuo), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Resíduos da base de TESTE (Linha azul e pontos laranjas)
  geom_line(data = df_res_teste,
            aes(x = Data, y = Residuo),
            color = "#0072B2", linewidth = 0.8) +
  geom_point(data = df_res_teste, 
             aes(x = Data, y = Residuo), 
             color = "#D55E00", size = 2.5) +
  
  # Escala e Rótulos
  escala_x +
  labs(
    x = NULL,
    y = "Resíduo"
  ) +
  tema_base

ggsave("residuos.png", width = 9, height = 6)
graphics.off()

#### Apêndice 2 ####

ver = plot(obj_int_mod4,
           plot = "ggplot2")

modelo_f = forecast(obj_loglik_mod4,
                    t = 12,
                    plot = "ggplot2")

df_previsao <- data.frame(
  Data = base_teste$data,
  Prediction = modelo_f$forecast$Prediction,
  C.I.lower = modelo_f$forecast$C.I.lower,
  C.I.upper = modelo_f$forecast$C.I.upper
)

df_estimacao = data.frame(
  Data = base_treino$data,
  Prediction = obj_int_mod4$ft[1,]
)

ggplot() +
  # Highlight do período de previsão (fundo azul claro)
  # annotate("rect", 
  #          xmin = min(base_teste$data), 
  #          xmax = max(base_teste$data), 
  #          ymin = -Inf, ymax = Inf, 
  #          alpha = 0.15, fill = "#0072B2") +
  
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  geom_ribbon(data = df_previsao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "#0072B2", alpha = 0.3) +
  
  geom_line(data = df_estimacao, 
            aes(x = Data, y = Prediction), 
            color = "gray20", linewidth = 0.8) +
  
  # Linha da previsão FORA da amostra (Teste) - Azul forte
  geom_line(data = df_previsao, 
            aes(x = Data, y = Prediction), 
            color = "#0072B2", linewidth = 1.1) +
  
  # Pontos do histórico (Cinza)
  geom_point(data = base_treino, 
             aes(x = data, y = indice_venda), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Pontos reais do período de teste (Laranja - para destaque)
  geom_point(data = base_teste, 
             aes(x = data, y = indice_venda), 
             color = "#D55E00", size = 2.5) +
  
  # Estilo e Rótulos
  escala_x +
  labs(
    x        = NULL,
    y        = "Número-Índice (2022=100)"
  ) +
  tema_base

ggsave("ap1_prev_um_passo.png", width = 9, height = 6)
graphics.off()

#### Resíduos ####


# Calculando os resíduos (Real - Previsto)
df_res_treino <- data.frame(
  Data = base_treino$data,
  Residuo = base_treino$indice_venda - df_estimacao$Prediction
)

df_res_teste <- data.frame(
  Data = base_teste$data,
  Residuo = base_teste$indice_venda - df_previsao$Prediction
)

ggplot() +
  # Linha de referência no Zero
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 0.8) +
  
  # Linha vertical separando treino e teste
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  # Resíduos da base de TREINO (Linha e pontos cinzas)
  geom_line(data = df_res_treino,
            aes(x = Data, y = Residuo),
            color = "gray50", linewidth = 0.5, alpha = 0.7) +
  geom_point(data = df_res_treino, 
             aes(x = Data, y = Residuo), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Resíduos da base de TESTE (Linha azul e pontos laranjas)
  geom_line(data = df_res_teste,
            aes(x = Data, y = Residuo),
            color = "#0072B2", linewidth = 0.8) +
  geom_point(data = df_res_teste, 
             aes(x = Data, y = Residuo), 
             color = "#D55E00", size = 2.5) +
  
  # Escala e Rótulos
  escala_x +
  labs(
    x = NULL,
    y = "Resíduo"
  ) +
  tema_base

ggsave("ap1_residuos.png", width = 9, height = 6)
graphics.off()

#### Previsão do segundo melhor modelo ####

plot(obj_int_reg2)

modelo_f = forecast(obj_int_reg2,
                    t = 12,
                    plot = "ggplot2",
                    cartao.Covariate = base_teste$cartao)

df_previsao <- data.frame(
  Data = base_teste$data,
  Prediction = modelo_f$forecast$Prediction,
  C.I.lower = modelo_f$forecast$C.I.lower,
  C.I.upper = modelo_f$forecast$C.I.upper
)

df_estimacao = data.frame(
  Data = base_treino$data,
  Prediction = modelo_f$data$Prediction[-c((nrow(base)-12+1):nrow(base))],
  C.I.lower = modelo_f$data$C.I.lower[-c((nrow(base)-12+1):nrow(base))],
  C.I.upper = modelo_f$data$C.I.upper[-c((nrow(base)-12+1):nrow(base))]
)

ggplot() +
  # Highlight do período de previsão (fundo azul claro)
  # annotate("rect", 
  #          xmin = min(base_teste$data), 
  #          xmax = max(base_teste$data), 
  #          ymin = -Inf, ymax = Inf, 
  #          alpha = 0.15, fill = "#0072B2") +
  
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  geom_ribbon(data = df_previsao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "#0072B2", alpha = 0.3) +
  
  geom_ribbon(data = df_estimacao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "gray20", alpha = 0.3) +
  
  geom_line(data = df_estimacao, 
            aes(x = Data, y = Prediction), 
            color = "gray20", linewidth = 0.8) +
  
  # Linha da previsão FORA da amostra (Teste) - Azul forte
  geom_line(data = df_previsao, 
            aes(x = Data, y = Prediction), 
            color = "#0072B2", linewidth = 1.1) +
  
  # Pontos do histórico (Cinza)
  geom_point(data = base_treino, 
             aes(x = data, y = indice_venda), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Pontos reais do período de teste (Laranja - para destaque)
  geom_point(data = base_teste, 
             aes(x = data, y = indice_venda), 
             color = "#D55E00", size = 2.5) +
  
  # Estilo e Rótulos
  escala_x +
  labs(
    x        = NULL,
    y        = "Número-Índice (2022=100)"
  ) +
  tema_base

ggsave("ap3_previsao.png", width = 9, height = 6)
graphics.off()

#### Resíduos ####


# Calculando os resíduos (Real - Previsto)
df_res_treino <- data.frame(
  Data = base_treino$data,
  Residuo = base_treino$indice_venda - df_estimacao$Prediction
)

df_res_teste <- data.frame(
  Data = base_teste$data,
  Residuo = base_teste$indice_venda - df_previsao$Prediction
)

ggplot() +
  # Linha de referência no Zero
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 0.8) +
  
  # Linha vertical separando treino e teste
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  # Resíduos da base de TREINO (Linha e pontos cinzas)
  geom_line(data = df_res_treino,
            aes(x = Data, y = Residuo),
            color = "gray50", linewidth = 0.5, alpha = 0.7) +
  geom_point(data = df_res_treino, 
             aes(x = Data, y = Residuo), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Resíduos da base de TESTE (Linha azul e pontos laranjas)
  geom_line(data = df_res_teste,
            aes(x = Data, y = Residuo),
            color = "#0072B2", linewidth = 0.8) +
  geom_point(data = df_res_teste, 
             aes(x = Data, y = Residuo), 
             color = "#D55E00", size = 2.5) +
  
  # Escala e Rótulos
  escala_x +
  labs(
    x = NULL,
    y = "Resíduo"
  ) +
  tema_base

ggsave("ap3_residuos.png", width = 9, height = 6)
graphics.off()


df_previsao <- data.frame(
  Data = base_teste$data,
  Prediction = modelo_f$forecast$Prediction,
  C.I.lower = modelo_f$forecast$C.I.lower,
  C.I.upper = modelo_f$forecast$C.I.upper
)

df_estimacao = data.frame(
  Data = base_treino$data,
  Prediction = obj_int_reg2$ft[1,]
)

ggplot() +
  # Highlight do período de previsão (fundo azul claro)
  # annotate("rect", 
  #          xmin = min(base_teste$data), 
  #          xmax = max(base_teste$data), 
  #          ymin = -Inf, ymax = Inf, 
  #          alpha = 0.15, fill = "#0072B2") +
  
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  geom_ribbon(data = df_previsao, 
              aes(x = Data, ymin = C.I.lower, ymax = C.I.upper), 
              fill = "#0072B2", alpha = 0.3) +
  
  geom_line(data = df_estimacao, 
            aes(x = Data, y = Prediction), 
            color = "gray20", linewidth = 0.8) +
  
  # Linha da previsão FORA da amostra (Teste) - Azul forte
  geom_line(data = df_previsao, 
            aes(x = Data, y = Prediction), 
            color = "#0072B2", linewidth = 1.1) +
  
  # Pontos do histórico (Cinza)
  geom_point(data = base_treino, 
             aes(x = data, y = indice_venda), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Pontos reais do período de teste (Laranja - para destaque)
  geom_point(data = base_teste, 
             aes(x = data, y = indice_venda), 
             color = "#D55E00", size = 2.5) +
  
  # Estilo e Rótulos
  escala_x +
  labs(
    x        = NULL,
    y        = "Número-Índice (2022=100)"
  ) +
  tema_base

ggsave("ap3_prev_um_passo.png", width = 9, height = 6)
graphics.off()

#### Resíduos ####


# Calculando os resíduos (Real - Previsto)
df_res_treino <- data.frame(
  Data = base_treino$data,
  Residuo = base_treino$indice_venda - df_estimacao$Prediction
)

df_res_teste <- data.frame(
  Data = base_teste$data,
  Residuo = base_teste$indice_venda - df_previsao$Prediction
)

ggplot() +
  # Linha de referência no Zero
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 0.8) +
  
  # Linha vertical separando treino e teste
  geom_vline(xintercept = as.Date("2025-05-01"), 
             linetype = "dashed", color = "black", linewidth = 0.7) +
  
  # Resíduos da base de TREINO (Linha e pontos cinzas)
  geom_line(data = df_res_treino,
            aes(x = Data, y = Residuo),
            color = "gray50", linewidth = 0.5, alpha = 0.7) +
  geom_point(data = df_res_treino, 
             aes(x = Data, y = Residuo), 
             color = "darkgreen", size = 1.2, alpha = 0.8) +
  
  # Resíduos da base de TESTE (Linha azul e pontos laranjas)
  geom_line(data = df_res_teste,
            aes(x = Data, y = Residuo),
            color = "#0072B2", linewidth = 0.8) +
  geom_point(data = df_res_teste, 
             aes(x = Data, y = Residuo), 
             color = "#D55E00", size = 2.5) +
  
  # Escala e Rótulos
  escala_x +
  labs(
    x = NULL,
    y = "Resíduo"
  ) +
  tema_base

ggsave("ap3_residuos_um_passo.png", width = 9, height = 6)
graphics.off()

