##Carregando pacotes necessarios##
library(pacman)
pacman::p_load(ggplot2,dplyr,vars,urca,quantmod,tseries,xts,urca)

##Carregando base de dados
acoes<-c("PETR4.SA","^BVSP")
getSymbols(acoes, src="yahoo", from="2023-01-01")

dt<-seq(as.Date("2023-01-01"), by="day", length.out=975)#Criando datas para colar junto aos time series

##Transformando ambos os dados e juntando eles##
ibov<-ibov%>%
  as.data.frame()%>%
  mutate(data=dt, .before=1)%>%
  select(-BVSP.Adjusted, BVSP.Volume)%>%
  mutate(IBOV_norm = (BVSP.Close/ first(BVSP.Close))*100
         )

petr4<-petr4%>% #Transformando petr4 em uma data series
  as.data.frame()%>%
  mutate(data = dt, .before=1)%>%
  select(-PETR4.SA.Adjusted, PETR4.SA.Volume)%>%
  mutate(PETR4_norm = (PETR4.SA.Close/ first(PETR4.SA.Close))*100
         )

dados<-inner_join(petr4,ibov, by="data")#Juntando ambos os dados

dados<-dados%>%
  select(-PETR4.SA.Open,-PETR4.SA.High,-PETR4.SA.Low,-PETR4.SA.Close,-BVSP.Open,-BVSP.High,-BVSP.Low,-BVSP.Close)%>%
  mutate(lpetr4_norm = log(PETR4_norm),
         libov_norm = log(IBOV_norm))

##Carregando gráfico para análise visual##
ggplot(dados, aes(x=data))+
  geom_line(aes(y=PETR4_norm, color = "PETR4 NORMALIZADO"), linewidth = 0.8)+
  geom_line(aes(y=IBOV_norm, color = "IBOVESPA NORMALIZADO"), linewidth = 0.8)+
  labs(
    title="PETRA VS IBOVESPA (BASE 100)",
    x="Data",
    y="ÍNDICE (INÍCIO = 100)"
  )+
  theme_minimal()

##Teste de Tendencia Linear##
dados$t<-1:nrow(dados)

tend_linear_petr4= lm(PETR4_norm ~ t, data = dados)
tend_quad_petr4= lm(PETR4_norm~t+t^2, data = dados)

summary(tend_linear_petr4)        
summary(tend_quad_petr4)

tend_linear_ibov = lm(IBOV_norm ~t, data = dados)
tend_quad_ibov = lm(IBOV_norm ~t+t^2,data = dados)

summary(tend_linear_ibov)
summary(tend_quad_ibov)

##Teste de Raíz Unitária, em resumo, Séries I(1)##
adf.test(dados$libov_norm)#nao estacionário
adf.test(dados$lpetr4_norm)#nao estacionário

dlibov_norm<-diff(dados$libov_norm)
dlpetr4_norm<-diff(dados$lpetr4_norm)

adf.test(dlibov_norm)#nao estacionário
adf.test(dlpetr4_norm)#nao estacionário

##Fazendo teste de ENGLE-GRANGER##
reg_eg <- lm(lpetr4_norm ~ libov_norm, data = dados)
summary(reg_eg)

##Verificando estacionáriedade de resíduos##
residuos<-residuals(reg_eg)

teste_eg <- ur.df(residuos, type = "none", selectlags = "AIC")#Verificando estacionariedade dos resíduos por meio de Dickey-Fuller simples
summary(teste_eg)

#Visualização rápida dos resíduos para inspecionar reversão à média
par(mfrow = c(1,1))
plot(residuos, type = "l", main = "Resíduos da Regressão de Longo Prazo", ylab = "Resíduo")
abline(h = 0, col = "red", lty = 2)

##Criando processo semelhante para Johansen
series_johansen<-dados[,c("lpetr4_norm","libov_norm")]

selecao_lags<-VARselect(series_johansen,lag.max = 10,type="const")
selecao_lags$selection

teste_johansen_trace<-ca.jo(
  series_johansen,
  type = "trace",
  ecdet = "const",
  K = 2)

summary(teste_johansen_trace) #Sem cointegração, h0 não rejeitado para 10%
