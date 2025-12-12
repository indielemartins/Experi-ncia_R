# Experi-ncia_R
Determinantes Socioeconômicos da Renda per Capita: Uma análise do  Impacto do Analfabetismo e da Urbanização

install.packages("readxlsx")

library(readxl)

dados2010 <- read_excel("D:/Usuário/Desktop/econometria/2010renda2.xlsx")

names(dados2010)[3] <- "Y"
names(dados2010)[4] <- "X1"
names(dados2010)[5] <- "X2"

regressao2010 <- lm(Y~X1 + X2, data=dados2010)
summary(regressao2010)

#---------------------------------------------------$
# Para o ano de 2022

dados2022 <-read_excel("D:/Usuário/Desktop/econometria/2022renda.xlsx")

names(dados2022)[3] <- "y"
names(dados2022)[4] <- "x1"
names(dados2022)[5] <- "x2"

regressao2022 <- lm(y~x1+x2, data=dados2022)

summary(regressao2022)
#----------------------------------------

# 1. Teste de Autocorrelação (Breusch-Godfrey)
# PARA 2010
bgtest(regressao2010)
# PARA 2022
bgtest(regressao2022)


# 2. Teste de Multicolinearidade (VIF)
# PARA 2010
vif(regressao2010)
# PARA 2022
vif(regressao2022)


# --- TESTE DE HETEROCEDASTICIDADE (BREUSCH-PAGAN) ---
if(!require(lmtest)) install.packages("lmtest")
library(lmtest)

# PARA 2010
print("Teste de Heterocedasticidade - 2010")
bptest(regressao2010)

# PARA 2022
print("Teste de Heterocedasticidade - 2022")
bptest(regressao2022)


# 3. Teste de Heterocedasticidade (Breusch-Pagan)
# PARA 2010
bptest(regressao2010)
# PARA 2022
bptest(regressao2022)


# Teste de endogeneidade
# PARA 2010
ivreg(formula = Y ~ X1 + X2 | Z + X2, data = dados2010)
# PARA 2022
ivreg(formula = y ~ x + x2 | z + x2, data = dados2022)
