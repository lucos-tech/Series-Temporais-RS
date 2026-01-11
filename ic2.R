library(lmtest)
library(astsa)
library(forecast)
agro <- ts(df$Agropecuaria)

ts.plot(agro)
adf.test(agro)
dagro <- diff(agro)
ts.plot(dagro) #heterocedástica
acf(agro)
pacf(agro)


lagro <- log(agro)
ts.plot(lagro)
adf.test(lagro)
acf(lagro)
pacf(lagro)

dlagro <- diff(lagro)
ts.plot(dlagro)
adf.test(dlagro)
acf(dlagro)
pacf(dlagro)

ddlagro <- diff(dlagro, lag = 4)
ts.plot(ddlagro)
adf.test(ddlagro)
acf(ddlagro)
pacf(ddlagro)

m1 <- sarima(lagro, 2,1,1, 2, 1, 0, 4)


mod1 <- arima(lagro, order = c(2,1,1), seasonal = list(order = c(2,1,0), period = 4))

Box.test(residuals(mod1), type = "Ljung-Box", lag = 50)
Box.test(residuals(mod1)^2, type = "Ljung-Box", lag = 12) 

p1 <- forecast(mod1, h = 4)

autoplot(p1) +
  ggtitle("Previsão do Setor Agropecuário") +
  ylab("Valor do PIB (Log)") +
  xlab("Tempo") +
  theme_minimal()

#-----------------------------------------------------------------------------
library(astsa)
library(forecast)
ind <- ts(df$Industria)

ts.plot(ind)
acf2(ind)
adf.test(ind)
dind <- diff(ind)
acf2(dind)
ts.plot(dind)
adf.test(dind)
dsind <- diff(dind, lag = 4)
ts.plot(dsind)
acf2(dsind)
m2 <- sarima(ind, 0,1,0, 0, 1, 1, 4) #foi o menos pior
mod2 <- arima(ind, order = c(0,1,0), seasonal = list(order = c(0,1,1), period = 4))
#modelo ruido branc e sig
print(summary(mod2))
checkresiduals(mod2)
Box.test(residuals(mod2), type = "Ljung-Box", lag = 10) 


serv <- ts(df$Servicos)

autoplot(serv) + ggtitle("PIB - Serviços") + ylab("Valor do PIB")
adf.test(serv)
acf2(serv)
dserv <- diff(serv)
ts.plot(dserv)
acf2(dserv)
d2serv <- diff(dserv, lag = 4)
ts.plot(d2serv)
acf2(d2serv)
m3 <- sarima(serv, 1,1,1, 0, 1, 1, 4) #ver outliers dps

mod3 <- arima(serv, order = c(1,1,1), seasonal = list(order = c(0,1,1), period = 4))
  
ma3 <- auto.arima(serv, seasonal = TRUE, stationary = FALSE) #ARIMA(5,1,0 com drift)
print(summary(ma3))
checkresiduals(ma3)


p1 <- forecast(mod3, h = 4)

autoplot(p1) +
  ggtitle("Previsão do Setor de Serviços") +
  ylab("Valor do PIB") +
  xlab("Tempo") +
  theme_minimal()








total <- ts(df$Total)

autoplot(total) + ggtitle("PIB - Total") + ylab("Valor do PIB")
adf.test(total)

dtotal <- diff(total)

ltotal <- log(total)
ts.plot(ltotal)
dltotal <- diff(ltotal)
ts.plot(dltotal)
acf2(dltotal)
dlstotal <- diff(dltotal, lag = 4)
ts.plot(dlstotal)
acf2(dlstotal)

m4 <- sarima(ltotal, 0,1,1, 1, 1, 1, 4) #autoarima gostou do (0,1,1) mas ele recomenda um drift
mod4 <- arima(ltotal, order = c(0,1,1), seasonal = list(order = c(1,1,1), period = 4))
print(summary(mod4))
checkresiduals(mod4)
AIC(mod4)

moda4 <-auto.arima(ltotal, seasonal = TRUE, stationary = FALSE, trace = TRUE)
moda4  #autoarima recomenda (0,0,1 com drift)

#ver o que é esse drift, pois anda ajudando




pme <- ts(df$precip_media_estadual)

autoplot(pme) + ggtitle("Precip. media estadual") + ylab("Precip Media")
adf.test(pme)
acf2(pme)
lpme <- log(pme)
ts.plot(lpme)
acf2(lpme)
adf.test(lpme)
dlpme <- diff(lpme)
adf.test(dlpme)

m5 <- sarima(lpme, 1,1,0)


mod5 <- arima(logpme, order = c(1,1,0), seasonal = list(order = c(0,0,0), period = 4))
str(pme)
mod5
print(summary(mod5))
checkresiduals(mod5)
Box.test(residuals(mod5), type = "Ljung-Box", lag = 20)
#deu certo, mas nao estacionaria sem diferenciação??? ARIMA(1,0,0)



tme <- ts(df$temp_media_estadual)

autoplot(tme) + ggtitle("Temp. media estadual") + ylab("Temp Media")
adf.test(tme)
acf2(tme)
dtme <- diff(tme, lag = 4)
adf.test(dtme)

m6 <- sarima(tme, 0,0,0, 0, 1, 1, 4)

mod6 <- arima(tme, order = c(0,0,0), seasonal = list(order = c(0,1,1), period = 4))
print(summary(mod6))
checkresiduals(mod6)




dcme <- ts(df$dias_chuva_medio_estadual)

autoplot(dcme) + ggtitle("Dias chuva media estadual") + ylab("Dias chuva")
adf.test(dcme)
acf2(dcme)
ddcme <- diff(dcme)
adf.test(ddcme)
ts.plot(ddcme)
acf2(ddcme)
dsdcme <- diff(ddcme, lag = 4)

m7 <- sarima(dcme, 4,1,0, 0, 1, 1, 4)
mod7 <- arima(dcme, order = c(4,1,0), seasonal = list(order = c(0,1,1), period = 4))
print(summary(mod7))
checkresiduals(mod7)
Box.test(residuals(mod7), type = "Ljung-Box", lag = 50)


patm <- ts(df$pressao_atm_estadual)

autoplot(patm) + ggtitle("Pressão atmosférica media estadual") + ylab("Pressão (hPa)")
adf.test(dcme)
acf2(dcme)
datm <- diff(dcme)
adf.test(datm)
ts.plot(datm)
acf2(datm)
dsdcme <- diff(ddcme, lag = 4)
m8 <- sarima(patm, 1,1,1, 1, 1, 1, 4)
mod8 <- arima(dcme, order = c(1,1,1), seasonal = list(order = c(1,1,1), period = 4))
print(summary(mod8))
checkresiduals(mod8)
Box.test(residuals(mod8), type = "Ljung-Box", lag = 10)

vmx <- ts(df$vento_max_estadual)

autoplot(vmx) + ggtitle("Pressão atmosférica media estadual") + ylab("Pressão (hPa)")
adf.test(vmx)
acf2(vmx)
datm <- diff(dcme)
adf.test(datm)
ts.plot(datm)
acf2(datm)
dsdcme <- diff(ddcme, lag = 4)
m8 <- sarima(patm, 1,1,1, 1, 1, 1, 4)
mod8 <- arima(dcme, order = c(1,1,1), seasonal = list(order = c(1,1,1), period = 4))
print(summary(mod8))
checkresiduals(mod8)
Box.test(residuals(mod8), type = "Ljung-Box", lag = 10)




#---------------------------------


ccf(dagro, dlpme, lag = 12) 
ccf(dagro, dtme, lag = 40)
ccf(dagro, dsdcme, lag = 40)
ccf(dind, dlpme, lag = 12)  #os dias de chuva influencia negativamente 2 trimestres pra frente, ressaltamos o hiperargrupamento/suavizacao pelo formato dos dados. 
ccf(dind, dtme, lag = 40)
ccf(dind, dsdcme, lag = 40)
ccf(dserv, dlpme, lag = 40)
ccf(dserv, dtme, lag = 40)
ccf(dserv, dsdcme, lag = 40)
ccf(dlstotal, dlpme, lag = 8) # o PIB 2 trim de 2024 = 1 trimestre 2024 (lag 1), - chuva 1 trim 2023 (lag 5) + 4 trim 2022 (lag 6)
ccf(dlstotal, dtme, lag = 12) # a temperatura do 1 trimestre afetao pib total do segundo
ccf(dlstotal, dsdcme, lag= 15)

ccf(dlpme, dsdcme, lag = 40)
ccf(dlpme, dtme)
ccf(dtme, ddcme)


# o trabalho continua com os modelos de regressao para a conclusao



grangertest(dtme, dtotal)
grangertest(dtme, dagro)
grangertest(dlpme, dtotal)
grangertest(dlpme, dagro)




#---------------------------------------------------------
#todos aqueles que tiverem 2 serão sem outliers

df2 <- df[-c(82, 83, 84), ]


par(mfrow=c(1,1))
agro2 <- ts(df2$Agropecuaria)

autoplot(agro2) + ggtitle("PIB - Agropecuária") + ylab("Valor do PIB")
adf.test(agro2)
dagro2 <- diff(agro2)
ts.plot(dagro2) #heterocedástica
acf(agro)
pacf(agro)


lagro2 <- log(agro2)
ts.plot(lagro2)
adf.test(lagro2)
acf(lagro)
pacf(lagro)

dlagro2 <- diff(lagro2)
ts.plot(dlagro2)
adf.test(dlagro2)
acf(dlagro)
pacf(dlagro)

ddlagro2 <- diff(dlagro2, lag = 4)
ts.plot(ddlagro2)
adf.test(ddlagro2)
acf(ddlagro2)
pacf(ddlagro2)

m12 <- sarima(lagro2, 2,1,1, 2, 1, 0, 4)
mod12 <- arima(lagro2, order = c(2,1,1), seasonal = list(order = c(2,1,0), period = 4))
p1 <- forecast(mod1, h = 3)


par(mfrow=c(2,1))

plot(p1, main="Previsão do Setor Agropecuário", ylab="Valor do PIB")
plot(agro, main="PIB - Agropecuária", ylab="Valor do PIB")


forecast_errors <- compute_forecast_errors(lagro, p1)

print(forecast_errors)

accuracy(p1, lagro)

#--------------------------------------------------------

ind2 <- ts(df2$Industria)

autoplot(ind2) + ggtitle("PIB - Industria") + ylab("Valor do PIB")
acf2(ind2)
adf.test(ind2)
dind2 <- diff(ind2)
acf2(dind2)
ts.plot(dind2)
dsind2 <- diff(dind, lag = 4)
ts.plot(dsind2)
acf2(dsind2)
m22 <- sarima(ind, 0,1,0, 0, 1, 1, 4) #foi o menos pior
mod22 <- arima(ind, order = c(0,1,0), seasonal = list(order = c(0,1,1), period = 4))

p2 <- forecast(mod22, h = 3)


par(mfrow=c(2,1))

plot(p2, main="Previsão do Setor Agropecuário", ylab="Valor do PIB")
plot(ind, main="PIB - Agropecuária", ylab="Valor do PIB")


forecast_errors <- compute_forecast_errors(ind, p2)

print(forecast_errors)


par(mfrow=c(1,1))


#----------------------------------------------------------
serv2 <- ts(df2$Servicos)

m32 <- sarima(serv2, 1,1,1, 0, 1, 1, 4)

mod32 <- arima(serv2, order = c(1,1,1), seasonal = list(order = c(0,1,1), period = 4))

p3 <- forecast(mod32, h = 3)

par(mfrow=c(2,1))

plot(p3, main="Previsão do Setor de Serviços", ylab="Valor do PIB")
plot(serv, main="PIB - Serviços", ylab="Valor do PIB")


forecast_errors <- compute_forecast_errors(serv, p3)

print(forecast_errors)

#------------------------------------------------------------------
total2 <- ts(df2$Total)
ltotal2 <- log(total2)

m42 <- sarima(ltotal2, 0,1,1, 1, 1, 1, 4) #autoarima gostou do (0,1,1) mas ele recomenda um drift
mod42 <- arima(ltotal2, order = c(0,1,1), seasonal = list(order = c(1,1,1), period = 4))
p4 <- forecast(mod42, h = 3)

par(mfrow=c(2,1))

plot(p4, main="Previsão do PIB", ylab="Log do Valor do PIB")
plot(ltotal2, main="PIB - Total", ylab="Log do Valor do PIB")


forecast_errors <- compute_forecast_errors(ltotal, p4)

print(forecast_errors)

#-------------------------------------------------------------------------

pme2 <- ts(df2$precip_media_estadual)
lpme2 <- log(pme2)

m52 <- sarima(lpme2, 1,0,0)


mod52 <- arima(lpme2, order = c(1,1,0))


p5 <- forecast(mod52, h = 4)

par(mfrow=c(1,1))

plot(p5, main="Previsão da Precip. Méd. Estadual", ylab="Log da precip.")
plot(lpme, main="Precipitação Média Estadual", ylab="Log da precip.")


forecast_errors <- compute_forecast_errors(lpme, p5)

print(forecast_errors)

#-------------------------------------------------------------------
tme2 <- ts(df2$temp_media_estadual)
m62 <- sarima(tme2, 0,0,0, 0, 1, 1, 4)

mod62 <- arima(tme2, order = c(0,0,0), seasonal = list(order = c(0,1,1), period = 4))

p6 <- forecast(mod62, h = 3)


plot(p6, main="Previsão da Temp. Méd. Estadual", ylab="Temperatura")
plot(tme, main="Temperatura Média Estadual", ylab="Temperatura")


forecast_errors <- compute_forecast_errors(tme, p6)

print(forecast_errors)

#------------------------------------------------------------------------

dcme2 <- ts(df2$dias_chuva_medio_estadual)
m72 <- sarima(dcme2, 4,1,0, 0, 1, 1, 4)
mod72 <- arima(dcme2, order = c(4,1,0), seasonal = list(order = c(0,1,1), period = 4))
p7 <- forecast(mod72, h = 3)


plot(p7, main="Previsão dos dias de chuva", ylab="Dias de chuva")
plot(dcme2, main="Dias de chuva médio estadual", ylab="Dias de chuva")


forecast_errors <- compute_forecast_errors(dcme2, p7)

print(forecast_errors)
















library(TSA)
# seja y a sua série de PIB do RS

detectAO(mod1)
detectAO(mod1, robust=F)
detectIO(mod1)



detectAO(mod2)
detectAO(mod2, robust=F)
detectIO(mod2) #detectou coisas



detectAO(mod3) #detectou coisas
detectAO(mod3, robust=F)
detectIO(mod3) #detectou


detectAO(mod4)
detectAO(mod4, robust=F)
detectIO(mod4) #detectou

detectAO(mod5) #detectou
detectAO(mod5, robust=F)
detectIO(mod5) #detectou

detectAO(mod6)
detectAO(mod6, robust=F)
detectIO(mod6)

detectAO(mod7)
detectAO(mod7, robust=F)
detectIO(mod7)

 


















layout_matrix <- matrix(c(
  1, 3,
  2, 4,
  5, 7,
  6, 7
), nrow = 4, byrow = TRUE)

layout(layout_matrix, heights = rep(1, 4), widths = rep(1, 2))
par(mar = c(3, 3, 3, 1))

# Plot 1 – Série 1
ts.plot(pme, main = "Série pme")

# Plot 2 – Série 2
ts.plot(ind, main = "Série ind")

# Plot 3 – ACF da Série 1
acf(dlpme, main = "ACF dlpme")

# Plot 4 – PACF da Série 1
pacf(dlpme, main = "PACF dlpme")

# Plot 5 – ACF da Série 2
acf(dind, main = "ACF dind")

# Plot 6 – PACF da Série 2
pacf(dind, main = "PACF dind")

# Plot 7 – CCF
ccf(dind, dlpme, main = "CCF dind/dlpme", lag = 8)


ccf(dlstotal, dtme, lag = 12)
ccf(dind, dlpme, lag = 12)





















layout_matrix <- matrix(c(
  1, 2, 0,
  0, 3, 0
), nrow = 2, byrow = TRUE)

layout(layout_matrix, heights = rep(1, 4), widths = rep(1, 2))
par(mar = c(2, 2, 3, 2))

# Plot 1 – Série 1
pme <- ts(pme, start = c(2004, 1), frequency = 4)
ts.plot(pme, col = "darkblue", main = "pme")


# Plot 2 – Série 2
ind <- ts(ind, start = c(2004, 1), frequency = 4)
ts.plot(ind, col = "brown", main = "ind")

# Plot 3 – ACF da Série 1
tme <- ts(tme, start = c(2004, 1), frequency = 4)
ts.plot(tme, col = "red", main = "tme")

# Plot 4 – PACF da Série 1
total <- total(pme, start = c(2004, 1), frequency = 4)
ts.plot(total, main = "pib")

# Plot 5 – ACF da Série 2
pacf(dlpme)
pacf(dtme)
pacf(dind)
pacf(dlstotal)

# Plot 6 – PACF da Série 2
pacf(dind, main = "PACF dind")

# Plot 7 – CCF
ccf(dind, dlpme, main = "CCF dind/dlpme", lag = 8)


ccf(dlstotal, dtme, lag = 12)
ccf(dind, dlpme, lag = 12)








par(mfrow = c(1,1))

ccf(dind, dsdcme, lag = 8)
ccf(dlstotal, dlpme, lag = 8) # o PIB 2 trim de 2024 = 1 trimestre 2024 (lag 1), - chuva 1 trim 2023 (lag 5) + 4 trim 2022 (lag 6)
ccf(dlstotal, dtme, lag = 8) # a temperatura do 1 trimestre afetao pib total do segundo
  #os dias de chuva influencia negativamente 2 trimestres pra frente, ressaltamos o hiperargrupamento/suavizacao pelo formato dos dados. # Definir a matriz de layout para 6 gráficos (3 linhas x 2 colunas)
layout_matrix <- matrix(c(
  1, 2,
  3, 4,
  5, 6
), nrow = 3, ncol = 2, byrow = TRUE)

# Aplicar o layout
layout(layout_matrix)
par(mar = c(4, 4, 2, 2))  # Margens menores para caber todos os gráficos
par(mgp = c(2, 1, 0))     # Ajustar espaçamento dos eixos

# Converter as séries para objetos ts
pme_ts <- ts(dados_estado$precip_media_estadual, start = c(2004, 1), frequency = 4)
ind_ts <- ts(dados_estado$dias_chuva_medio_estadual, start = c(2004, 1), frequency = 4)
temp_ts <- ts(dados_estado$temp_media_estadual, start = c(2004, 1), frequency = 4)
pressao_ts <- ts(dados_estado$pressao_atm_estadual, start = c(2004, 1), frequency = 4)
vento_medio_ts <- ts(dados_estado$vento_medio_estadual, start = c(2004, 1), frequency = 4)
vento_max_ts <- ts(dados_estado$vento_max_estadual, start = c(2004, 1), frequency = 4)

# Plot 1 - Precipitação média
ts.plot(pme_ts, col = "darkblue", main = "Precipitação média do estado - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Plot 2 - Dias médios de chuva
ts.plot(ind_ts, col = "darkgreen", main = "Dias médios de chuva - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Plot 3 - Temperatura média
ts.plot(temp_ts, col = "red", main = "Temperatura Média do estado - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Plot 4 - Pressão atmosférica
ts.plot(pressao_ts, col = "brown", main = "Pressão atmosférica média do estado - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Plot 5 - Vento médio
ts.plot(vento_medio_ts, col = "gray", main = "Vento médio do estado - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Plot 6 - Vento máximo
ts.plot(vento_max_ts, col = "purple", main = "Vento máximo do estado - RS", 
        xlab = "Data", ylab = "Dias", gpars = list(cex.main = 0.9))

# Restaurar configurações padrão
layout(1)




# Configurar layout de 2x2 gráficos
par(mfrow = c(2, 2))
par(mar = c(4, 4, 3, 2))  # Margens: inferior, esquerda, superior, direita
par(mgp = c(2.5, 1, 0))   # Posição dos rótulos dos eixos

# Converter as séries para objetos ts (ajuste as datas conforme necessário)
# Supondo que os dados começam no primeiro trimestre de 2004
pib_agro_ts <- ts(df$Agropecuaria, start = c(2004, 1), frequency = 4)
pib_servicos_ts <- ts(df$Servicos, start = c(2004, 1), frequency = 4)
pib_industria_ts <- ts(df$Industria, start = c(2004, 1), frequency = 4)
pib_total_ts <- ts(df$Total, start = c(2004, 1), frequency = 4)

# Plot 1 - PIB Agropecuária
ts.plot(pib_agro_ts, col = "lightgreen", main = "PIB - Agropecuária", 
        xlab = "Ano", ylab = "Valor (R$)", 
        gpars = list(cex.main = 1.1, lwd = 2))

# Plot 2 - PIB Serviços
ts.plot(pib_servicos_ts, col = "steelblue", main = "PIB - Serviços", 
        xlab = "Ano", ylab = "Valor (R$)", 
        gpars = list(cex.main = 1.1, lwd = 2))

# Plot 3 - PIB Indústria
ts.plot(pib_industria_ts, col = "darkred", main = "PIB - Indústria", 
        xlab = "Ano", ylab = "Valor (R$)", 
        gpars = list(cex.main = 1.1, lwd = 2))

# Plot 4 - PIB Total
ts.plot(pib_total_ts, col = "black", main = "PIB - Total", 
        xlab = "Ano", ylab = "Valor (R$)", 
        gpars = list(cex.main = 1.1, lwd = 2))

# Restaurar configurações padrão
par(mfrow = c(1, 1))

# Apenas ACFs de todas as séries
par(mfrow = c(2, 5))
par(mar = c(2, 2, 3, 1))

# ACFs das séries de PIB
pacf(pib_agro_ts, main = "PACF PIB Agro", col = "darkgreen")
pacf(pib_servicos_ts, main = "PACF PIB Serv", col = "darkblue")
pacf(pib_industria_ts, main = "PACF PIB Ind", col = "red")
pacf(pib_total_ts, main = "PACF PIB Total", col = "purple")

# ACFs das séries climáticas
pacf(pme_ts, main = "PACF Precip", col = "darkblue")
pacf(ind_ts, main = "PACF Dias Chuva", col = "darkgreen")
pacf(temp_ts, main = "PACF Temp", col = "red")
pacf(pressao_ts, main = "PACF Pressão", col = "brown")
pacf(vento_medio_ts, main = "PACF Vento Méd", col = "gray")
pacf(vento_max_ts, main = "PACF Vento Max", col = "purple")

par(mfrow = c(1, 1))










library(ggplot2)
library(forecast)
library(gridExtra)

# Fazer previsões para 4 períodos à frente (h = 4)
p1 <- forecast(mod1, h = 4)
p2 <- forecast(mod2, h = 4)
p3 <- forecast(mod3, h = 4)
p4 <- forecast(mod4, h = 4)
p5 <- forecast(mod5, h = 4)
p6 <- forecast(mod6, h = 4)
p7 <- forecast(mod7, h = 4)



# Criar gráficos usando autoplot() para cada previsão
g1 <- autoplot(p1) + 
  ggtitle("Previsão - Modelo 1 (log(Agropecuária))") +
  ylab("Valor do PIB") +
  xlab("Tempo") +
  theme_minimal()

g2 <- autoplot(p2) + 
  ggtitle("Previsão - Modelo 2 (Serviços)") +
  ylab("Valor do PIB") +
  xlab("Tempo") +
  theme_minimal()

g3 <- autoplot(p3) + 
  ggtitle("Previsão - Modelo 3 (Indústria)") +
  ylab("Valor do PIB") +
  xlab("Tempo") +
  theme_minimal()

g4 <- autoplot(p4) + 
  ggtitle("Previsão - Modelo 4 (log(PIB Total)") +
  ylab("Valor do PIB") +
  xlab("Tempo") +
  theme_minimal()

g5 <- autoplot(p5) + 
  ggtitle("Previsão - Modelo 5 (Precipitação)") +
  ylab("Valor") +
  xlab("Tempo") +
  theme_minimal()

g6 <- autoplot(p6) + 
  ggtitle("Previsão - Modelo 6 (Temperatura)") +
  ylab("Valor") +
  xlab("Tempo") +
  theme_minimal()

g7 <- autoplot(p7) + 
  ggtitle("Previsão - Modelo 7 (Dias de Chuva)") +
  ylab("Valor") +
  xlab("Tempo") +
  theme_minimal()



library(gridExtra)
# Exibir todos os gráficos juntos em uma grade 2x4
grid.arrange(g1, g2, g3, g4, g5, g6, g7, ncol = 2)



# Configurar layout para 3 gráficos em uma coluna
par(mfrow = c(3, 1))
par(mar = c(4, 4, 3, 2))  # Ajustar margens

# Primeiro CCF
ccf(dind, dlpme, main = "CCF: PIB Industrial vs Precipitação (lag = 8)", lag = 8, ylab = "Correlação Cruzada")

# Segundo CCF  
ccf(dlstotal, dtme, main = "CCF: PIB Total vs Temperatura (lag = 8)", lag = 8, ylab = "Correlação Cruzada")

# Terceiro CCF
ccf(dind, dlpme, main = "CCF: PIB Industrial vs Precipitação (lag = 8)", lag = 8, ylab = "Correlação Cruzada")

# Restaurar configurações padrão
par(mfrow = c(1, 1))