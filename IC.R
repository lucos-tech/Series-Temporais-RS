# Carregar pacotes
library(ggplot2)
library(lubridate)
library(dplyr)
library(tidyr)
library(readxl)
library(zoo)
library(patchwork)
library(purrr)
library(broom)
library(tseries)





pib <- read_excel("pibRS.xlsx", skip = 5)  # Pula as primeiras 5 linhas de cabeçalho

# Renomear colunas para facilitar o uso
colnames(pib)[1] <- "Periodo"
colnames(pib)[2] <- "Agropecuaria"
colnames(pib)[7] <- "Industria"
colnames(pib)[15] <- "Servicos"
colnames(pib)[18] <- "Total"

# Remover linhas com NA no Período (caso existam)
pib <- pib[!is.na(pib$Periodo), ]

parts <- strsplit(as.character(pib$Periodo), "\\.")
year <- sapply(parts, `[`, 1)
quarter_roman <- sapply(parts, `[`, 2)

# Converta algarismos romanos para números
quarter_num <- ifelse(quarter_roman == "I", 1,
                      ifelse(quarter_roman == "II", 2,
                             ifelse(quarter_roman == "III", 3, 4)))

# Crie o objeto yearqtr
pib$Periodo <- as.yearqtr(paste0(year, "-", quarter_num))

pib
# Criar séries temporais
ggplot(pib, aes(x = Periodo)) +
  geom_line(aes(y = Agropecuaria, color = "Agropecuária")) +
  geom_line(aes(y = Total, color = "Total")) +
  labs(title = "Séries Temporais do PIB do RS",
       x = "Ano",
       y = "Índice de Volume (Base 2002=100)",
       color = "Setor") +
  theme_minimal()


pib$Periodo <- as.Date(pib$Periodo, format = "%d/%m/%Y")

#agora, precisaria tirar uma média dos dados
#trimestrais das cidades para obter uma média
#para o RS

#provavelmente padronizar os dados caso necessário
#principalmente para aqueles com unidades discrepantes



remover_ultima_data <- function(dados, coluna_data) {
  ultima_data <- max(dados[[deparse(substitute(coluna_data))]])
  ultimo_trimestre <- quarter(ultima_data)
  ultimo_ano <- year(ultima_data)
  
  dados %>%
    filter(!(quarter({{coluna_data}}) == ultimo_trimestre & year({{coluna_data}}) == ultimo_ano))
}


# Leitura dos arquivos CSV
sanaugusto <- read.csv("santo_augusto.csv", sep=";", na.strings=c("null", "NaN"))
porto_alegre <- read.csv("porto_alegre.csv", sep=";", na.strings=c("null", "NaN"))
rio_grande <- read.csv("rio_grande.csv", sep=";", na.strings=c("null", "NaN"))
santa_maria <- read.csv("santa_maria.csv", sep=";", na.strings=c("null", "NaN"))
santana_livramento <- read.csv("santana_do_livramento.csv", sep=";", na.strings=c("null", "NaN"))

# Remoção de colunas vazias
sanaugusto <- sanaugusto[, colSums(is.na(sanaugusto)) < nrow(sanaugusto)]
porto_alegre <- porto_alegre[, colSums(is.na(porto_alegre)) < nrow(porto_alegre)]
rio_grande <- rio_grande[, colSums(is.na(rio_grande)) < nrow(rio_grande)]
santa_maria <- santa_maria[, colSums(is.na(santa_maria)) < nrow(santa_maria)]
santana_livramento <- santana_livramento[, colSums(is.na(santana_livramento)) < nrow(santana_livramento)]

# Renomear colunas
colnames(sanaugusto) <- c("data_medicao", "num_dias_precip", "precip_total", "pressao_atm", "temp_media", "vento_max", "vento_medio")
colnames(porto_alegre) <- c("data_medicao", "num_dias_precip", "precip_total", "pressao_atm", "temp_media", "vento_max", "vento_medio")
colnames(rio_grande) <- c("data_medicao", "num_dias_precip", "precip_total", "pressao_atm", "temp_media", "vento_max", "vento_medio")
colnames(santa_maria) <- c("data_medicao", "num_dias_precip", "precip_total", "pressao_atm", "temp_media", "vento_max", "vento_medio")
colnames(santana_livramento) <- c("data_medicao", "num_dias_precip", "precip_total", "pressao_atm", "temp_media", "vento_max", "vento_medio")

# Converter datas
sanaugusto$data_medicao <- as.Date(sanaugusto$data_medicao, format="%Y-%m-%d")
porto_alegre$data_medicao <- as.Date(porto_alegre$data_medicao, format="%Y-%m-%d")
rio_grande$data_medicao <- as.Date(rio_grande$data_medicao, format="%Y-%m-%d")
santa_maria$data_medicao <- as.Date(santa_maria$data_medicao, format="%Y-%m-%d")
santana_livramento$data_medicao <- as.Date(santana_livramento$data_medicao, format="%Y-%m-%d")

# Verificar valores faltantes
print(colSums(is.na(sanaugusto)))
print(colSums(is.na(porto_alegre)))
print(colSums(is.na(rio_grande)))
print(colSums(is.na(santa_maria)))
print(colSums(is.na(santana_livramento)))

# Preencher NA nas variáveis com a média mensal
sanaugusto_semna <- sanaugusto %>%
  mutate(mes = month(data_medicao)) %>%
  group_by(mes) %>%
  mutate(across(c(num_dias_precip, precip_total, pressao_atm, temp_media, vento_max, vento_medio),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()

porto_alegre_semna <- porto_alegre %>%
  mutate(mes = month(data_medicao)) %>%
  group_by(mes) %>%
  mutate(across(c(num_dias_precip, precip_total, pressao_atm, temp_media, vento_max, vento_medio),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()

rio_grande_semna <- rio_grande %>%
  mutate(mes = month(data_medicao)) %>%
  group_by(mes) %>%
  mutate(across(c(num_dias_precip, precip_total, pressao_atm, temp_media, vento_max, vento_medio),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()

santa_maria_semna <- santa_maria %>%
  mutate(mes = month(data_medicao)) %>%
  group_by(mes) %>%
  mutate(across(c(num_dias_precip, precip_total, pressao_atm, temp_media, vento_max, vento_medio),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()

santana_livramento_semna <- santana_livramento %>%
  mutate(mes = month(data_medicao)) %>%
  group_by(mes) %>%
  mutate(across(c(num_dias_precip, precip_total, pressao_atm, temp_media, vento_max, vento_medio),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()


santana_livramento_semna <- remover_ultima_data(santana_livramento_semna, data_medicao)
santa_maria_semna <- remover_ultima_data(santa_maria_semna, data_medicao)
rio_grande_semna <- remover_ultima_data(rio_grande_semna, data_medicao)
porto_alegre_semna <- remover_ultima_data(porto_alegre_semna, data_medicao)
sanaugusto_semna <- remover_ultima_data(sanaugusto_semna, data_medicao)


# Gráficos separados (exemplo: precipitação total)
ggplot(sanaugusto_semna, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  labs(title = "Precipitação Total - Santo Augusto",
       x = "Data", y = "Precipitação (mm)") +
  theme_minimal()

ggplot(porto_alegre_semna, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  labs(title = "Precipitação Total - Porto Alegre",
       x = "Data", y = "Precipitação (mm)") +
  theme_minimal()

ggplot(rio_grande_semna, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  labs(title = "Precipitação Total - Rio Grande",
       x = "Data", y = "Precipitação (mm)") +
  theme_minimal()

ggplot(santa_maria_semna, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  labs(title = "Precipitação Total - Santa Maria",
       x = "Data", y = "Precipitação (mm)") +
  theme_minimal()

ggplot(santana_livramento_semna, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  labs(title = "Precipitação Total - Santana do Livramento",
       x = "Data", y = "Precipitação (mm)") +
  theme_minimal()


# Gráficos de num_dias_precip
ggplot(sanaugusto_semna, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  labs(title = "Nº de Dias com Precipitação - Santo Augusto", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(porto_alegre_semna, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  labs(title = "Nº de Dias com Precipitação - Porto Alegre", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(rio_grande_semna, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  labs(title = "Nº de Dias com Precipitação - Rio Grande", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(santa_maria_semna, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  labs(title = "Nº de Dias com Precipitação - Santa Maria", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(santana_livramento_semna, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  labs(title = "Nº de Dias com Precipitação - Santana do Livramento", x = "Data", y = "Dias") +
  theme_minimal()



# Gráficos de temp_media
ggplot(sanaugusto_semna, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média - Santo Augusto", x = "Data", y = "°C") +
  theme_minimal()

ggplot(porto_alegre_semna, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média - Porto Alegre", x = "Data", y = "°C") +
  theme_minimal()

ggplot(rio_grande_semna, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média - Rio Grande", x = "Data", y = "°C") +
  theme_minimal()

ggplot(santa_maria_semna, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média - Santa Maria", x = "Data", y = "°C") +
  theme_minimal()

ggplot(santana_livramento_semna, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média - Santana do Livramento", x = "Data", y = "°C") +
  theme_minimal()





summary_vars <- function(df, cidade) {
  cat("\n==============================\n")
  cat("Estatística Descritiva -", cidade, "\n")
  cat("==============================\n")
  print(summary(df[, c("num_dias_precip", "precip_total", "temp_media", "pressao_atm", "vento_max", "vento_medio")]))
}

summary_vars(sanaugusto_semna, "Santo Augusto")
summary_vars(porto_alegre_semna, "Porto Alegre")
summary_vars(rio_grande_semna, "Rio Grande")
summary_vars(santa_maria_semna, "Santa Maria")
summary_vars(santana_livramento_semna, "Santana do Livramento")




decompor_serie_temporal <- function(df, data_col, value_col, title = "") {
  # Verificar pacotes necessários
  if (!requireNamespace("lubridate", quietly = TRUE)) {
    stop("O pacote lubridate é necessário. Instale com install.packages('lubridate')")
  }
  
  # Criar série temporal
  data_inicio <- c(
    lubridate::year(min(df[[data_col]])),
    lubridate::month(min(df[[data_col]]))
  )
  
  ts_data <- ts(
    df[[value_col]],
    start = data_inicio,
    frequency = 12
  )
  
  # Decompor a série
  decomposicao <- decompose(ts_data)
  
  # Plotar com layout personalizado
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mfrow = c(4, 1), mar = c(3, 4, 2, 2), oma = c(0, 0, 2, 0))
  
  plot(decomposicao$x, main = "Série Original", col = "blue", xlab = "")
  plot(decomposicao$trend, main = "Tendência", col = "red", xlab = "")
  plot(decomposicao$seasonal, main = "Sazonalidade", col = "green4", xlab = "")
  plot(decomposicao$random, main = "Resíduos", col = "purple", xlab = "")
  
  if (title != "") {
    title(main = title, outer = TRUE)
  }
}


# Exemplo de uso:
decompor_serie_temporal(
  df = sanaugusto_semna,
  data_col = "data_medicao",
  value_col = "temp_media",
  title = "Decomposição da Temperatura Média - Santo Augusto"
)

decompor_serie_temporal(
  df = porto_alegre_semna,
  data_col = "data_medicao",
  value_col = "temp_media",
  title = "Decomposição da Temperatura Média - Porto Alegre"
)

decompor_serie_temporal(
  df = santana_livramento_semna,
  data_col = "data_medicao",
  value_col = "temp_media",
  title = "Decomposição da Temperatura Média - Santana do Livramento"
)

decompor_serie_temporal(
  df = rio_grande_semna,
  data_col = "data_medicao",
  value_col = "temp_media",
  title = "Decomposição da Temperatura Média - Rio Grande"
)

decompor_serie_temporal(
  df = santa_maria_semna,
  data_col = "data_medicao",
  value_col = "temp_media",
  title = "Decomposição da Temperatura Média - Santa Maria"
)



decompor_serie_temporal(
  df = sanaugusto_semna,
  data_col = "data_medicao",
  value_col = "precip_total",
  title = "Decomposição da Precipitação Total - Santo Augusto"
)

decompor_serie_temporal(
  df = porto_alegre_semna,
  data_col = "data_medicao",
  value_col = "precip_total",
  title = "Decomposição da Precipitação Total  - Porto Alegre"
)

decompor_serie_temporal(
  df = santana_livramento_semna,
  data_col = "data_medicao",
  value_col = "precip_total",
  title = "Decomposição da Precipitação Total  - Santana do Livramento"
)

decompor_serie_temporal(
  df = rio_grande_semna,
  data_col = "data_medicao",
  value_col = "precip_total",
  title = "Decomposição da Precipitação Total  - Rio Grande"
)

decompor_serie_temporal(
  df = santa_maria_semna,
  data_col = "data_medicao",
  value_col = "precip_total",
  title = "Decomposição da Precipitação Total  - Santa Maria"
)




decompor_serie_temporal(
  df = sanaugusto_semna,
  data_col = "data_medicao",
  value_col = "num_dias_precip",
  title = "Decomposição do Número de dias de precipitação - Santo Augusto"
)

decompor_serie_temporal(
  df = porto_alegre_semna,
  data_col = "data_medicao",
  value_col = "num_dias_precip",
  title = "Decomposição do Número de dias de precipitação  - Porto Alegre"
)

decompor_serie_temporal(
  df = santana_livramento_semna,
  data_col = "data_medicao",
  value_col = "num_dias_precip",
  title = "Decomposição do Número de dias de precipitação  - Santana do Livramento"
)

decompor_serie_temporal(
  df = rio_grande_semna,
  data_col = "data_medicao",
  value_col = "num_dias_precip",
  title = "Decomposição do Número de dias de precipitação - Rio Grande"
)

decompor_serie_temporal(
  df = santa_maria_semna,
  data_col = "data_medicao",
  value_col = "num_dias_precip",
  title = "Decomposição do Número de dias de precipitação  - Santa Maria"
)



# Criar variável de cidade
sanaugusto_semna$cidade <- "Santo Augusto"
porto_alegre_semna$cidade <- "Porto Alegre"
rio_grande_semna$cidade <- "Rio Grande"
santa_maria_semna$cidade <- "Santa Maria"
santana_livramento_semna$cidade <- "Santana do Livramento"

df_unido <- bind_rows(sanaugusto_semna, porto_alegre_semna, rio_grande_semna,
                      santa_maria_semna, santana_livramento_semna)

# Gráfico facetado - Precipitação
ggplot(df_unido, aes(x = data_medicao, y = precip_total)) +
  geom_line(color = "blue") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Precipitação Total por Cidade", x = "Data", y = "mm") +
  theme_minimal()

# Gráfico facetado - Temperatura
ggplot(df_unido, aes(x = data_medicao, y = temp_media)) +
  geom_line(color = "red") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Temperatura Média por Cidade", x = "Data", y = "°C") +
  theme_minimal()

# Gráfico facetado - Nº dias com precipitação
ggplot(df_unido, aes(x = data_medicao, y = num_dias_precip)) +
  geom_line(color = "darkgreen") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Nº de Dias com Precipitação por Cidade", x = "Data", y = "Dias") +
  theme_minimal()


# Gráfico facetado - Nº dias com precipitação
ggplot(df_unido, aes(x = data_medicao, y = pressao_atm)) +
  geom_line(color = "brown") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Pressão atmosférica por Cidade", x = "Data", y = "Pressão") +
  theme_minimal()

ggplot(df_unido, aes(x = data_medicao, y = vento_max)) +
  geom_line(color = "purple") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Pressão atmosférica por Cidade", x = "Data", y = "Rajada máxima") +
  theme_minimal()


ggplot(df_unido, aes(x = data_medicao, y = vento_medio)) +
  geom_line(color = "grey") +
  facet_wrap(~ cidade, scales = "free_y") +
  labs(title = "Pressão atmosférica por Cidade", x = "Data", y = "Rajada média") +
  theme_minimal()


# Função para criar gráficos combinados por cidade
plot_clima_por_cidade <- function(df) {
  # Lista de cidades únicas
  cidades <- unique(df$cidade)
  
  # Loop para criar um gráfico por cidade
  for (cidade in cidades) {
    # Filtrar dados para a cidade atual
    dados_cidade <- df %>% filter(cidade == !!cidade)
    
    # Criar gráfico combinado
    p <- ggplot(dados_cidade, aes(x = data_medicao)) +
      geom_line(aes(y = precip_total, color = "Precipitação"), size = 0.8) +
      geom_line(aes(y = temp_media * 10, color = "Temperatura"), size = 0.8) + # Escala ajustada
      geom_line(aes(y = num_dias_precip * 5, color = "Dias com Precip"), size = 0.8) + # Escala ajustada
      scale_y_continuous(
        name = "Precipitação (mm)",
        sec.axis = sec_axis(~./10, name = "Temperatura Média (°C)"),
        limits = c(0, max(dados_cidade$precip_total) * 1.1)
      ) +
      scale_color_manual(values = c("Precipitação" = "blue", 
                                    "Temperatura" = "red", 
                                    "Dias com Precip" = "darkgreen")) +
      labs(title = paste("Indicadores Climáticos -", cidade),
           x = "Data",
           color = "Variável") +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    print(p)
  }
}


plot_clima_por_cidade(df_unido)



dados_trimestrais_alt <- bind_rows(
  sanaugusto_semna, porto_alegre_semna, rio_grande_semna,
  santa_maria_semna, santana_livramento_semna
) %>%
  mutate(
    data_trimestre = floor_date(data_medicao, "quarter")  # Arredonda para o início do trimestre
  ) %>%
  group_by(cidade = rep(c("Santo Augusto", "Porto Alegre", "Rio Grande", 
                          "Santa Maria", "Santana do Livramento"),
                        sapply(list(sanaugusto_semna, porto_alegre_semna, rio_grande_semna,
                                    santa_maria_semna, santana_livramento_semna), nrow)),
           data_trimestre) %>%
  summarise(
    precip_total = sum(precip_total, na.rm = TRUE),
    dias_chuva = sum(num_dias_precip, na.rm = TRUE),
    temp_media = mean(temp_media, na.rm = TRUE),
    pressao_atm = mean(pressao_atm, na.rm = TRUE),
    vento_max = mean(vento_max, na.rm = TRUE),
    vento_medio = mean(vento_medio, na.rm = TRUE),
    .groups = "drop"
  )


dados_trimestrais_alt

agro_chuva <- ggplot() +
  geom_line(
    data = dados_trimestrais_alt %>% filter(cidade == "Rio Grande"),
    aes(x = data_trimestre, y = precip_total, color = "Precipitação (mm)"), 
    linewidth = 1
  ) +
  geom_line(
    data = pib,
    aes(x = Periodo, y = Agropecuaria, color = "Agropecuária"),
    linewidth = 1,
    linetype = "solid"
  ) +
  scale_y_continuous(
    name = "Precipitação (mm)",
    sec.axis = sec_axis(~ . * 10, name = "PIB")
  ) +
  labs(
    title = paste("Precipitação vs. PIB - Rio Grande"), #muda o nome da cidade
    x = "Trimestre",
    color = "Variável"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("Precipitação (mm)" = "blue", "Agropecuária" = "red"))





dados_estado <- dados_trimestrais_alt %>%
  group_by(data_trimestre) %>%  # Agrupa por data trimestral
  summarise(
    # Média da precipitação total (soma seria mais física, mas seguindo seu pedido)
    precip_media_estadual = mean(precip_total, na.rm = TRUE),
    # Média da temperatura média
    temp_media_estadual = mean(temp_media, na.rm = TRUE),
    pressao_atm_estadual = mean(pressao_atm, na.rm = TRUE),
    vento_max_estadual = mean(vento_max, na.rm = TRUE),
    vento_medio_estadual = mean(vento_medio, na.rm = TRUE),
    # Média dos dias de chuva
    dias_chuva_medio_estadual = mean(dias_chuva, na.rm = TRUE)
  ) %>%
  ungroup()


ggplot(dados_estado, aes(x = data_trimestre, y = precip_media_estadual)) +
  geom_line(color = "darkblue") +
  labs(title = "Precipitação média do estado - RS", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(dados_estado, aes(x = data_trimestre, y = dias_chuva_medio_estadual)) +
  geom_line(color = "darkgreen") +
  labs(title = "Dias médios de chuva - RS", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(dados_estado, aes(x = data_trimestre, y = temp_media_estadual)) +
  geom_line(color = "red") +
  labs(title = "Temperatura Média do estado - RS", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(dados_estado, aes(x = data_trimestre, y = pressao_atm_estadual)) +
  geom_line(color = "brown") +
  labs(title = "Pressão atmosférica média do estado - RS", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(dados_estado, aes(x = data_trimestre, y = vento_medio_estadual)) +
  geom_line(color = "gray") +
  labs(title = "Vento médio do estado - RS", x = "Data", y = "Dias") +
  theme_minimal()

ggplot(dados_estado, aes(x = data_trimestre, y = vento_max_estadual)) +
  geom_line(color = "purple") +
  labs(title = "Pressão atmosférica média do estado - RS", x = "Data", y = "Dias") +
  theme_minimal()


summary(dados_estado)


decompor_serie_temporal_trimestral <- function(df, data_col, value_col, title = "") {
  # Verificar pacotes necessários
  if (!requireNamespace("lubridate", quietly = TRUE)) {
    stop("O pacote lubridate é necessário. Instale com install.packages('lubridate')")
  }
  
  # Criar série temporal
  data_inicio <- c(
    lubridate::year(min(df[[data_col]])),
    lubridate::month(min(df[[data_col]]))
  )
  
  ts_data <- ts(
    df[[value_col]],
    start = data_inicio,
    frequency = 4
  )
  
  # Decompor a série
  decomposicao <- decompose(ts_data)
  
  # Plotar com layout personalizado
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mfrow = c(4, 1), mar = c(3, 4, 2, 2), oma = c(0, 0, 2, 0))
  
  plot(decomposicao$x, main = "Série Original", col = "blue", xlab = "")
  plot(decomposicao$trend, main = "Tendência", col = "red", xlab = "")
  plot(decomposicao$seasonal, main = "Sazonalidade", col = "green4", xlab = "")
  plot(decomposicao$random, main = "Resíduos", col = "purple", xlab = "")
  
  if (title != "") {
    title(main = title, outer = TRUE)
  }
}



decompor_serie_temporal_trimestral(
  df = dados_estado,
  data_col = "data_trimestre",
  value_col = "temp_media_estadual",
  title = "Decomposição da Temperatura Média - Rio Grande do Sul"
)


decompor_serie_temporal_trimestral(
  df = dados_estado,
  data_col = "data_trimestre",
  value_col = "precip_media_estadual",
  title = "Decomposição da Precipitação Média - Rio Grande do Sul"
)


decompor_serie_temporal_trimestral(
  df = dados_estado,
  data_col = "data_trimestre",
  value_col = "dias_chuva_medio_estadual",
  title = "Decomposição dos dias de chuva médio - Rio Grande do Sul"
)


df <- inner_join(
  pib %>% select(Periodo, Agropecuaria, Industria, Servicos, Total),
  dados_estado %>% select(data_trimestre, precip_media_estadual, temp_media_estadual, dias_chuva_medio_estadual, pressao_atm_estadual, vento_max_estadual, vento_medio_estadual),
  by = c("Periodo" = "data_trimestre")
)


install.packages("nlme")
library(nlme)

modelo_agro_temp <- lm(Agropecuaria ~ temp_media_estadual, data = df)
summary(modelo_agro_temp)

modelo_agro_precip <- lm(Agropecuaria ~ precip_media_estadual, data = df)
summary(modelo_agro_precip)

modelo_agro_dias <- lm(Agropecuaria ~ dias_chuva_medio_estadual, data = df)
summary(modelo_agro_dias)

modelo_agro_patm <- lm(Agropecuaria ~ pressao_atm_estadual, data = df)
summary(modelo_agro_patm)

modelo_agro_vmax <- lm(Agropecuaria ~ vento_max_estadual, data = df)
summary(modelo_agro_vmax)

model_agro_vmed <- lm(Agropecuaria ~ vento_medio_estadual, data = df)
summary(model_agro_vmed)


modelo_multi_agro <- lm(Agropecuaria ~ temp_media_estadual + dias_chuva_medio_estadual + vento_max_estadual, data = df)
summary(modelo_multi_agro)

ragro <- modelo_multi_agro$residuals

hist(ragro)
shapiro.test(ragro) #residuos nao normais
library(car)

#perform Durbin-Watson test
durbinWatsonTest(ragro)
# modelo com residuos com autocorrelação (ver durbinwatson), tentamos diff tudo, tentamos lag 

acf(ragro)

dmodelo_magro <- lm(diff(Agropecuaria, 4) ~ diff(dias_chuva_medio_estadual, 4) + diff(vento_max_estadual, 4), data = df)
summary(dmodelo_magro)

hist(dmodelo_magro$residuals)
shapiro.test(dmodelo_magro$residuals)
durbinWatsonTest(dmodelo_magro$residuals)


ts.plot(df$Agropecuaria)


tagr <- seq(1,length(df$Agropecuaria))

senagr <- sin(2*pi*tagr/4)
cosagr <- cos(2*pi*tagr/4)



periodoagro <- lm(log(Agropecuaria) ~  senagr + cosagr + tagr + tagr * tagr + temp_media_estadual + dias_chuva_medio_estadual + vento_max_estadual, data = df)
summary(periodoagro)


rperiodoagro <- periodoagro$residuals
shapiro.test(rperiodoagro)
durbinWatsonTest(rperiodoagro)
hist(rperiodoagro)
acf(rperiodoagro)

ts.plot(fitted(periodoagro))
ts.plot(df$Agropecuaria)






x <- cbind(df$temp_media_estadual, df$dias_chuva_medio_estadual, df$vento_max_estadual)

glsagro <- gls(log(Agropecuaria) ~   senagr + tagr + temp_media_estadual + dias_chuva_medio_estadual + vento_max_estadual, data = df, weights = varConstPower(form = ~  senagr + tagr + tagr * tagr + temp_media_estadual + dias_chuva_medio_estadual + vento_max_estadual), correlation = corARMA(p = 1, q = 0, form = ~ 1 | tagr))
summary(glsagro)

ts.plot(glsagro$residuals)

qqPlot(glsagro$residuals)

Box.test(glsagro$residuals, 4)

acf(glsagro$residuals)
#normalidade, mas ainda tem correlação no lag 4
#


library(mgcv)
gam_model <- gam(log(Agropecuaria) ~ s(temp_media_estadual) + s(dias_chuva_medio_estadual) + 
                   s(vento_max_estadual) + s(senagr) + s(cosagr) + s(tagr), data = df)
summary(gam_model)
plot(gam_model, pages = 1)


modelo_ind_temp <- lm(Industria ~ temp_media_estadual, data = df)
summary(modelo_ind_temp) #regressão significativa.

modelo_ind_precip <- lm(Industria ~ precip_media_estadual, data = df)
summary(modelo_ind_precip)

modelo_ind_dias <- lm(Industria ~ dias_chuva_medio_estadual, data = df)
summary(modelo_ind_dias) #regressão significativa

modelo_ind_patm <- lm(Industria ~ pressao_atm_estadual, data = df)
summary(modelo_ind_patm)

modelo_ind_vmax <- lm(Industria ~ vento_max_estadual, data = df)
summary(modelo_ind_vmax) #modelo bao

modelo_ind_vmed <- lm(Industria ~ vento_medio_estadual, data = df)
summary(modelo_ind_vmed)


modelo_multi_ind <- lm(Industria ~ dias_chuva_medio_estadual + temp_media_estadual + vento_medio_estadual, data = df)
summary(modelo_multi_ind) #provavelmente o unico modelo que explica bem


modelo_serv_temp <- lm(Servicos ~ temp_media_estadual, data = df)
summary(modelo_serv_temp) 

modelo_serv_precip <- lm(Servicos ~ precip_media_estadual, data = df)
summary(modelo_serv_precip)

modelo_serv_dias <- lm(Servicos ~ dias_chuva_medio_estadual, data = df)
summary(modelo_serv_dias)

modelo_serv_patm <- lm(Servicos ~ pressao_atm_estadual, data = df)
summary(modelo_serv_patm)

modelo_serv_vmax <- lm(Servicos ~ vento_max_estadual, data = df)
summary(modelo_serv_vmax)


modelo_mult_serv <- lm(Servicos ~ pressao_atm_estadual + vento_max_estadual, data = df)
summary(modelo_mult_serv)


modelo_econ_temp <- lm(Total ~ temp_media_estadual, data = df)
summary(modelo_econ_temp)

modelo_econ_precip <- lm(Total ~ precip_media_estadual, data = df)
summary(modelo_econ_precip)

modelo_econ_dias <- lm(Total ~ dias_chuva_medio_estadual, data = df)
summary(modelo_econ_dias)

modelo_econ_patm <- lm(Total ~ pressao_atm_estadual, data = df)
summary(modelo_econ_patm)

modelo_econ_vmax <- lm(Total ~ vento_max_estadual, data = df)
summary(modelo_econ_vmax)

modelo_multi_econ <- lm(Total ~ dias_chuva_medio_estadual + temp_media_estadual + pressao_atm_estadual + vento_max_estadual, data = df)
modelo_multi_econ_2 <- lm(Total ~ dias_chuva_medio_estadual + temp_media_estadual + pressao_atm_estadual + vento_medio_estadual, data = df)
summary(modelo_multi_econ)
summary(modelo_multi_econ_2)

modelos <- list(
  Agro_temp   = modelo_agro_temp,
  Agro_precip = modelo_agro_precip,
  Agro_dias   = modelo_agro_dias,
  
  Ind_temp    = modelo_ind_temp,
  Ind_precip  = modelo_ind_precip,
  Ind_dias    = modelo_ind_dias,
  
  Serv_temp   = modelo_serv_temp,
  Serv_precip = modelo_serv_precip,
  Serv_dias   = modelo_serv_dias,
  
  Econ_temp   = modelo_econ_temp,
  Econ_precip = modelo_econ_precip,
  Econ_dias   = modelo_econ_dias
)

resumo_modelos <- lapply(modelos, function(mod) {
  tidy_mod <- tidy(mod)
  glance_mod <- glance(mod)
  
  data.frame(
    Modelo = deparse(mod$call$formula),
    Termo  = tidy_mod$term[2],  # Ignora intercepto
    P_value = tidy_mod$p.value[2],
    R2_ajustado = glance_mod$adj.r.squared
  )
}) %>% bind_rows(.id = "Nome_modelo")

# Ordenar por significância crescente
resumo_ordenado <- resumo_modelos %>%
  arrange(P_value)

print(resumo_ordenado)


# alguns modelos sao significativos: ind_temp, ind_dias, econ_dias, serv_precip, econ_precip e agro_dias, todos os rsquared sao baixos.







acf(residuals(modelo_ind_temp), main = "ACF Resíduos: Indústria vs Temperatura")
acf(residuals(modelo_ind_dias), main = "ACF Resíduos: Indústria vs Dias de chuva")
acf(residuals(modelo_ind_precip), main = "ACF Resíduos: Indústria vs Precipitação")
acf(residuals(modelo_econ_dias), main = "ACF Resíduos: PIB vs Dias de chuva")
acf(residuals(modelo_econ_temp), main = "ACF Resíduos: PIB vs Temperatura")
acf(residuals(modelo_econ_precip), main = "ACF Resíduos: PIB vs Precipitação")
acf(residuals(modelo_serv_temp), main = "ACF Resíduos: Serviços vs Temperatura")
acf(residuals(modelo_serv_dias), main = "ACF Resíduos: Serviços vs Dias de chuva")
acf(residuals(modelo_serv_precip), main = "ACF Resíduos: Serviços vs Precipitação")
acf(residuals(modelo_agro_precip), main = "ACF Resíduos: Agropecuária vs Precipitação")
acf(residuals(modelo_agro_temp), main = "ACF Resíduos: Agropecuária vs Temperatura")
acf(residuals(modelo_agro_dias), main = "ACF Resíduos: Agropecuária vs Dias de chuva")


acf(diff(residuals(modelo_serv_dias))) #tendencia mascarou a sazonalidade, fizemos diff
acf(diff(residuals(modelo_serv_temp)))
acf(diff(residuals(modelo_ind_temp)), main = "ACF Resíduos: Indústria vs Temperatura")
acf(diff(residuals(modelo_ind_dias)), main = "ACF Resíduos: Indústria vs Dias de chuva")
acf(diff(residuals(modelo_ind_precip)), main = "ACF Resíduos: Indústria vs Precipitação")
acf(diff(residuals(modelo_econ_dias)), main = "ACF Resíduos: PIB vs Dias de chuva")
acf(diff(residuals(modelo_econ_temp)), main = "ACF Resíduos: PIB vs Temperatura")
acf(diff(residuals(modelo_econ_precip)), main = "ACF Resíduos: PIB vs Precipitação")
acf(diff(residuals(modelo_serv_precip)), main = "ACF Resíduos: Serviços vs Precipitação")
acf(diff(residuals(modelo_agro_precip)), main = "ACF Resíduos: Agropecuária vs Precipitação")
acf(diff(residuals(modelo_agro_temp)), main = "ACF Resíduos: Agropecuária vs Temperatura")
acf(diff(residuals(modelo_agro_dias)), main = "ACF Resíduos: Agropecuária vs Dias de chuva")



#22/05/2025


adf.test(df$Agropecuaria)  # Teste Augmented Dickey-Fuller
adf.test(df$precip_media_estadual)   #a serie de precip media estadual é não estacionária, possivelmente causando erros correlacionados.

#todas as outras séries foram testadas, a única não estacionária foi a precip média estadual graças ao evento extremo de 2024.


# Adicionar dummies ao dataframe original
df <- df %>%
  mutate(
    trimestre = quarter(Periodo),
    Q1 = as.numeric(trimestre == 1),
    Q2 = as.numeric(trimestre == 2),
    Q3 = as.numeric(trimestre == 3)
    # Q4 é o baseline (quando Q1=Q2=Q3=0)
  )




sazonal_agroprecip <- lm(
  Agropecuaria ~ precip_media_estadual + Q1 + Q2 + Q3,
  data = df
)




sazrobust_agroprecip <- lm(
  Agropecuaria ~ precip_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)


sazrobust_agrodias <- lm(
  Agropecuaria ~ dias_chuva_medio_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_agrotemp <- lm(
  Agropecuaria ~ temp_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_indprecip <- lm(
  Industria ~ precip_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_indias <- lm(
  Industria ~ dias_chuva_medio_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_indtemp <- lm(
  Industria ~ temp_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_servprecip <- lm(
  Servicos ~ precip_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_servdias <- lm(
  Servicos ~ dias_chuva_medio_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_servtemp <- lm(
  Servicos ~ temp_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_econprecip <- lm(
  Total ~ precip_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_econdias <- lm(
  Total ~ dias_chuva_medio_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)

sazrobust_econtemp <- lm(
  Total ~ temp_media_estadual + Q1 + Q2 + Q3 + Q1*precip_media_estadual + Q2*precip_media_estadual + Q3*precip_media_estadual,
  data = df
)



summary(sazrobust_agrodias)  #intercepto p valor 0.02 e Q2:precip_media_estadual 0.02, outras n sig.
summary(sazrobust_agroprecip) #intercepto p valor 0.02 e Q2:precip_media_estadual 0.02
summary(sazrobust_agrotemp) #apenas Q2:precip_media_estadual significativo
summary(sazrobust_econdias) #intercepto muito signficativo, o resto nao
summary(sazrobust_econprecip) #mesma coisa
summary(sazrobust_econtemp) #nada significativo
summary(sazrobust_indias) #intercepto e beta_1(dias_chuva_medio_estadual) bem significativos, "Q4":precip_media_estadual signifcativo
summary(sazrobust_indprecip) #intercepto significativo
summary(sazrobust_indtemp) #intercepto significativo, coef. angular significativo em 0.1
summary(sazrobust_servdias) #intercepto significativo
summary(sazrobust_servprecip) #intercepto significativo
summary(sazrobust_servtemp) #temp_media estadual significativo

#interacao entre os trimestres e o x

sazrobust_agroprecip #(estimativas do q1, q2, q3)
summary(sazrobust_agroprecip) #nao sao significativos b0 e b1

acf(diff(residuals(sazrobust_econdias)))
acf(diff(residuals(sazrobust_econprecip)))
acf(diff(residuals(sazrobust_econtemp)))
acf(diff(residuals(sazrobust_indias)))
acf(diff(residuals(sazrobust_indprecip)))
acf(diff(residuals(sazrobust_indtemp)))
acf(diff(residuals(sazrobust_servdias)))
acf(diff(residuals(sazrobust_servprecip)))
acf(diff(residuals(sazrobust_servtemp)))



sazrobustsig_multi <- lm(
  Total ~ 
    dias_chuva_medio_estadual +   # Signif. em inddias
    precip_media_estadual +       # Signif. em agro (Q2) e ind (Q4)
    temp_media_estadual +         # Signif. em servtemp e indtemp (0.1)
    # Interações sazonais significativas
    Q2:precip_media_estadual +    # Signif. em agro
    (1-Q1-Q2-Q3):precip_media_estadual +    # Signif. em ind
    Q1 + Q2 + Q3,                 # Componentes trimestrais
  data = df
)

#colinearidade (VIF > 10 é problemático) E apenas Q1, dias chuva medio e precip media nao tiveram col.
car::vif(sazrobustsig_multi)

# Resumo do modelo
summary(sazrobustsig_multi)

#bom, o modelo multilinear nao deu certo
#vamos testar arima e sarima para todos




#----------------------------------------------------------------------------------------------







