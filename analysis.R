#Bibliotecas###################################################################
library(dplyr)  
library(tidyr)
library(gmodels)
library(matrixStats)
library(corrplot)
library(lsr)
library(geosphere)
library(ggplot2)
library(vcd)
library(lmtest)
library(car)
library(olsrr)
library(tseries)
library(MASS)
library(sandwich)
library(lm.beta)
library(sf)
library(tigris)

################################################################################

#Leitura do dataset#############################################################
albany <- read.csv("listings.csv", header=TRUE, dec=".")
################################################################################

#Gráfico da capa################################################################

# Obter o contorno da cidade de Albany
options(tigris_use_cache = TRUE)
city_map <- places(state = "NY", cb = TRUE, class = "sf") %>% 
  filter(NAME == "Albany")

# Converter os pontos
meus_pontos_sf <- st_as_sf(albany, 
                           coords = c("longitude", "latitude"), 
                           crs = st_crs(city_map))

# 4. Criar o Mapa Final (Sem divisões internas)
ggplot() +
  # Camada 1: Apenas o contorno preenchido da cidade
  geom_sf(data = city_map, fill = "#f0f0f0", color = "black", size = 0.8) +
  
  # Camada 2: Pontos
  geom_sf(data = meus_pontos_sf, aes(color = neighbourhood), size = 3, alpha = 0.8) +
  
  # Focar o zoom apenas na cidade
  coord_sf(xlim = st_bbox(city_map)[c(1,3)], 
           ylim = st_bbox(city_map)[c(2,4)], 
           expand = FALSE) +
  
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    legend.position = "right"
  ) +
  labs(
    title = "Distribuição de Listagens: Albany",
    color = "Bairro"
  )
################################################################################

#Estatisticas iniciais#####################################
head(albany)
nrow(albany)
ncol(albany)

str(albany)

colSums(is.na(albany))

summary(albany)

#Frequencias da vars categoroicas
vars_categoricas <- c("neighbourhood", "room_type")

for (var in vars_categoricas) {
  cat("\n--- Frequência Relativa (%):", var, "---\n")
  
  tabela <- round(prop.table(table(albany[[var]], useNA = "ifany")) * 100, 2)
  
  print(sort(tabela, decreasing = TRUE))
  cat("-------------------------------------------\n")
}

################################################################################

#Transformação das variáveis####################################################

#Retirar os metadados, as vars com 100% valores vazios
albany_limpo <-  albany[, -c(1,2,3,4,5,18)]
str(albany_limpo)

# Transformação logarítmica do preço
albany_limpo$log_price <- log(albany_limpo$price)

#Retirar as linhas onde o price não tem valores
albany_limpo <- albany_limpo[!is.na(albany_limpo$log_price), ] 

albany_limpo$log_minimum_nights <- log(albany_limpo$minimum_nights)

# Transformação em fator
albany_limpo$room_type <- as.factor(albany_limpo$room_type)
albany_limpo$neighbourhood <- as.factor(albany_limpo$neighbourhood)

# Tratamento de datas
albany_limpo$last_review <- as.Date(albany_limpo$last_review)
# Data de referência: 2025-11-07
albany_limpo$days_last_review <- as.numeric(as.Date("2025-11-07") - albany_limpo$last_review)

summary(albany_limpo)

# Tratamento de valores omissos e limpeza
albany_limpo$days_last_review[is.na(albany_limpo$days_last_review)] <- 0

# Criação da variável indicadora de reviews
albany_limpo$has_review <- ifelse(albany_limpo$number_of_reviews > 0, 1, 0)

colunas_para_remover1 <- c("last_review", "reviews_per_month", "number_of_reviews_ltm", "number_of_reviews")

# Criar o dataset filtrando as colunas
albany_limpo <- albany_limpo[, !names(albany_limpo) %in% colunas_para_remover1]

str(albany_limpo)

albany_limpo <- albany_limpo %>%
  mutate(macrozone = case_when(
    neighbourhood %in% c("SECOND WARD", "THIRD WARD", "FOURTH WARD", "SIXTH WARD") ~ "Core",
    neighbourhood %in% c("SEVENTH WARD", "EIGHTH WARD", "NINTH WARD", "TENTH WARD", "ELEVENTH WARD") ~ "Mid",
    neighbourhood %in% c("FIRST WARD", "FIFTH WARD", "TWELFTH WARD", "THIRTEENTH WARD", "FOURTEENTH WARD", "FIFTEENTH WARD") ~ "Outer",
    TRUE ~ NA_character_ 
  ))

# Converter para fator
albany_limpo$macrozone <- factor(albany_limpo$macrozone, levels = c("Core", "Mid", "Outer"))

# Validar 
table(albany_limpo$macrozone, useNA = "always")
str(albany_limpo)


# colunas a retirar
colunas_para_remover2 <- c("neighbourhood")

# Criar o dataset final filtrando as colunas
albany_limpo <- albany_limpo[, !names(albany_limpo) %in% colunas_para_remover2]

str(albany_limpo)
summary(albany_limpo)

#Frequencias das novas vars categóricas
vars_categoricas <- c("room_type", "macrozone")

for (var in vars_categoricas) {
  cat("\n--- Frequência Relativa (%):", var, "---\n")
  
  tabela <- round(prop.table(table(albany_limpo[[var]], useNA = "ifany")) * 100, 2)
  
  print(sort(tabela, decreasing = TRUE))
  cat("-------------------------------------------\n")
}

################################################################################

#Criação variavel distância#####################################################
lat_centro <-  42.6506
lon_centro <-  -73.7600

albany_distancia <- albany_limpo

#Criar a coluna de distância em km
albany_distancia$dist_centro <- distHaversine(
  matrix(c(albany_limpo$longitude, albany_limpo$latitude), ncol = 2),
  c(lon_centro, lat_centro)
) / 1000 # Dividir por 1000 para converter metros em km
str(albany_distancia)

# colunas a remover
colunas_para_remover3 <- c("latitude","longitude")

# Criar o dataset final filtrando as colunas
albany_distancia <- albany_distancia[, !names(albany_distancia) %in% colunas_para_remover3]


################################################################################

#Análise descritiva#############################################################
summary(albany_distancia)
nrow(albany_distancia)

vars_excluir <- c("log_price", "log_minimum_nights")

m_cor <- cor(
  albany_distancia[, setdiff(names(albany_distancia)[sapply(albany_distancia, is.numeric)], vars_excluir)],
  use = "pairwise.complete.obs"
)


m_cor[is.na(m_cor)] <- 0

#Matriz de correlações
corrplot(m_cor, 
         method = "color",           
         type = "upper",              
         addCoef.col = "black",       
         number.cex = 0.7,            
         tl.col = "black",            
         tl.srt = 45,                 
         tl.cex = 0.6,                
         diag = FALSE,                
         title = "\nMatriz de Correlação Completa (Albany)",
         mar = c(0,0,2,0))

# V de Crammer entre room_type e macrozone
tabela1 <- table(albany_distancia$room_type, albany_distancia$macrozone)
assocstats(tabela1)$cramer

# Eta entre room_type e log_price
anova_price <- aov(log_price ~ room_type, data = albany_limpo)
summary_anova <- summary(anova_price)[[1]]
eta_price <- sqrt(summary_anova["room_type", "Sum Sq"] / sum(summary_anova["Sum Sq"]))
print(eta_price)

# Eta entre room_type e availability_365
anova_avail <- aov(availability_365 ~ room_type, data = albany_distancia)
summary_avail <- summary(anova_avail)[[1]]
eta_avail <- sqrt(summary_avail["room_type", "Sum Sq"] / sum(summary_avail["Sum Sq"]))
print(eta_avail)

# Eta entre macrozone e log_price
anova_macro_p <- aov(log_price ~ macrozone, data = albany_distancia)
summary_macro_p <- summary(anova_macro_p)[[1]]
eta_macro_p <- sqrt(summary_macro_p["macrozone", "Sum Sq"] / sum(summary_macro_p["Sum Sq"]))
print(eta_macro_p)

# Eta entre macrozone e days_last_review (Nota: esta tem NAs, o R ignora-os na aov)
anova_days <- aov(days_last_review ~ macrozone, data =albany_distancia)
summary_days <- summary(anova_days)[[1]]
eta_days <- sqrt(summary_days["macrozone", "Sum Sq"] / sum(summary_days["Sum Sq"]))
print(eta_days)


resultados <- data.frame(
  Relacao = c("room_type vs macrozone", "room_type vs log_price", 
              "room_type vs availability", "macrozone vs log_price", 
              "macrozone vs days_review"),
  Metrica = c("Cramer's V", "Eta", "Eta", "Eta", "Eta"),
  Valor = c(assocstats(tabela1)$cramer, eta_price, eta_avail, eta_macro_p, eta_days)
)

print(resultados)

#Frequencias relativas das vars categoricas
vars_categoricas <- names(albany_distancia)[sapply(albany_distancia, is.factor)]


for (var in vars_categoricas) {
  cat("\n--- Frequência Relativa (%):", var, "---\n")
  
  
  tabela <- round(prop.table(table(albany_distancia[[var]], useNA = "ifany")) * 100, 2)
  
  
  print(sort(tabela, decreasing = TRUE))
  cat("-------------------------------------------\n")
}

#Box Plot
albany_matrix <- albany_distancia %>%
  dplyr::select(log_price, room_type, macrozone, has_review) %>%
  mutate(across(-log_price, as.character)) %>%
  pivot_longer(cols = -log_price, names_to = "variavel", values_to = "valor")

ggplot(albany_matrix, aes(x = valor, y = log_price, fill = variavel)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1, outlier.alpha = 0.4) +
  facet_wrap(~variavel, scales = "free_x") + 
  theme_minimal() +
  labs(
    title = "Matriz de Box Plots: Log_Price vs Atributos",
    x = "Categorias",
    y = "Logaritmo do Preço"
  ) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.background = element_rect(fill = "lightgrey"),
    strip.text = element_text(face = "bold")
  ) +
  scale_fill_manual(values = c("room_type" = "#4DBBD5", 
                               "macrozone" = "#E64B35", 
                               "has_review" = "#00A087"))

#Gráfico de dispersão

albany_continuas <- albany_distancia %>%
  dplyr::select(log_price, dist_centro, availability_365, 
                days_last_review, calculated_host_listings_count, log_minimum_nights) %>%
  pivot_longer(cols = -log_price, names_to = "variavel", values_to = "valor")

ggplot(albany_continuas, aes(x = valor, y = log_price)) +
  geom_point(alpha = 0.3, color = "steelblue", size = 1) + 
  facet_wrap(~variavel, scales = "free_x", ncol = 2) +
  theme_minimal() +
  labs(
    title = "Relação entre Preço e Variáveis Contínuas",
    subtitle = "Linha vermelha indica a tendência (Correlação)",
    x = "Valor da Variável",
    y = "Logaritmo do Preço"
  )

################################################################################

#Criação dos Modelos########################################################################
modelo1 <- lm(log_price~room_type + 
                log_minimum_nights + 
                availability_365 + 
                calculated_host_listings_count + 
                days_last_review + 
                has_review + 
                macrozone+
                dist_centro,
              data=albany_distancia) #com todas as variáveis e sem interações

summary(modelo1)
vif(modelo1)
par(mfrow=c(2,2))
plot(modelo1)

modelo2 <- lm(log_price~room_type + 
                log_minimum_nights + 
                availability_365 + 
                calculated_host_listings_count + 
                days_last_review + 
                macrozone+
                dist_centro,
              data=albany_distancia) #menos has_review

summary(modelo2)
vif(modelo2)
par(mfrow=c(2,2))
plot(modelo2)

modelo3 <- lm(log_price~room_type + 
                log_minimum_nights + 
                availability_365 + 
                calculated_host_listings_count + 
                macrozone+
                dist_centro,
              data=albany_distancia) #menos days_last_review

summary(modelo3)
vif(modelo3)
par(mfrow=c(2,2))
plot(modelo3)

modelo4 <- lm(log_price~room_type + 
                availability_365 + 
                calculated_host_listings_count + 
                macrozone+dist_centro,
              data=albany_distancia) #menos log_minimum_nights

summary(modelo4)
vif(modelo4)
par(mfrow=c(2,2))
plot(modelo4)


modelo5 <- lm(log_price ~ room_type + 
                 availability_365 + 
                calculated_host_listings_count + 
                 dist_centro,
              data = albany_distancia) #sem macrozone

# teste F para comparar os dois modelos
anova(modelo5, modelo4)

summary(modelo5)
vif(modelo5)
par(mfrow=c(2,2))
plot(modelo5)

crPlots(modelo5)

modelo6 <- lm(log_price~room_type + 
                availability_365 + 
                calculated_host_listings_count +
                dist_centro + 
                I(dist_centro^2),
              data=albany_distancia) #mais dist_centro^2

summary(modelo6)
vif(modelo6)
par(mfrow=c(2,2))
plot(modelo6)

crPlots(modelo6)

modelo7 <- lm(log_price~room_type + 
                availability_365 + 
                calculated_host_listings_count +
                log(dist_centro),
              data=albany_distancia) #mais logaritmo de dist_centro menos dist_centro^2

summary(modelo7)
vif(modelo7)
par(mfrow=c(2,2))
plot(modelo7)

crPlots(modelo7)

modelo8 <- lm(log_price~room_type + 
                availability_365 +  
                I(availability_365^2)+
                calculated_host_listings_count +
                log(dist_centro),
              data=albany_distancia) #mais availability_365^2

summary(modelo8)
vif(modelo8)
par(mfrow=c(2,2))
plot(modelo8)

crPlots(modelo8)

modelo9 <- lm(log_price~room_type + 
                exp(availability_365)+
                calculated_host_listings_count +
                log(dist_centro),
              data=albany_distancia) #mais exp(availability_365) e menos availability^2 (Overfitting)

summary(modelo9)
par(mfrow=c(2,2))
plot(modelo9)

crPlots(modelo9)

modelo10 <- lm(log_price~room_type + 
                 availability_365+ 
                 I(availability_365^2) +
                 I(availability_365^3)+
                calculated_host_listings_count +
                 log(dist_centro),
              data=albany_distancia) #mais availability^3 sem exp(availabity)

summary(modelo10)
vif(modelo10)
par(mfrow=c(2,2))
plot(modelo10)

crPlots(modelo10)

modelo11 <- lm(log_price~room_type 
               + availability_365+ 
                 I(availability_365^2) +
                 I(availability_365^3) + 
                 I(availability_365^4)+
                 calculated_host_listings_count +
                 log(dist_centro),
               data=albany_distancia) #mais availability^4

summary(modelo11)
vif(modelo11)
par(mfrow=c(2,2))
plot(modelo11)

crPlots(modelo11)
# compara os modelos formalmente
anova(modelo10, modelo11)

modelo12 <- lm(log_price~room_type + 
                 availability_365+ 
                 I(availability_365^2) +
                 I(availability_365^3) + 
                 I(availability_365^4)+ 
                 I(availability_365^5)+
                 calculated_host_listings_count +
                 log(dist_centro),
               data=albany_distancia)#mais availability^5

summary(modelo12)
vif(modelo12)
par(mfrow=c(2,2))
plot(modelo12)

crPlots(modelo12)
# teste F para comparar os dois modelos
anova(modelo11, modelo12)

modelo13 <- lm(log_price ~ room_type + 
                      log(availability_365 + 1) + 
                      calculated_host_listings_count +
                      log(dist_centro),
                    data = albany_distancia) #mais log(availability_365 + 1) menos availability^5
summary(modelo13)
crPlots(modelo13)

modelo14 <- lm(log_price ~ room_type + 
                 availability_365 + 
                 calculated_host_listings_count +I(calculated_host_listings_count^2) +
                 log(dist_centro),
               data = albany_distancia) #mais calculated_host_listings_count^2 menos log(availability_365 + 1)
summary(modelo14)
crPlots(modelo14)

modelo15 <- lm(log_price ~ room_type + 
                 availability_365 + 
                 log(calculated_host_listings_count) +
                 log(dist_centro),
               data = albany_distancia) #mais log(calculated_host_listings_count) menos calculated_host_listings_count^2
summary(modelo15)
crPlots(modelo15)

modelo16 <- lm(log_price ~ room_type + 
                 availability_365 + 
                 calculated_host_listings_count + 
                 I(calculated_host_listings_count^2) +
                 log(dist_centro) + 
                 log_minimum_nights,
               data = albany_distancia) #mais log(minimum_nights) com calculated_host_listings_count^2
summary(modelo16)
crPlots(modelo16)

modelo17 <- lm(log_price ~ room_type * log_minimum_nights + 
                 availability_365 + 
                 calculated_host_listings_count + 
                 I(calculated_host_listings_count^2) +
                 log(dist_centro),
               data = albany_distancia) #mais room_type*log(minimum_nights)
summary(modelo17)

modelo18 <- lm(log_price ~ room_type + availability_365 + 
                      calculated_host_listings_count + 
                      I(calculated_host_listings_count^2) +
                      log(dist_centro) +
                      has_review * days_last_review,
                    data = albany_distancia) #mais has_review * days_last_review menos room_type*log(minimum_nights)
summary(modelo18)

modelo19 <- lm(log_price ~ availability_365 + 
                 calculated_host_listings_count + 
                 I(calculated_host_listings_count^2) +
                 room_type*log(dist_centro),
               data = albany_distancia) #mais room_type * log(dist_centro) menos has_review * days_last_review
summary(modelo19)
vif(modelo19)
par(mfrow=c(2,2))
plot(modelo19)

modelo20 <- lm(log_price ~ availability_365 + 
                    calculated_host_listings_count + 
                    I(calculated_host_listings_count^2) + 
                    room_type * log(dist_centro) +
                    room_type * macrozone,
                  data = albany_distancia) #mais room_type*macrozone
summary(modelo20)
vif(modelo20)


modelo21 <- lm(log_price ~ availability_365+ 
                    calculated_host_listings_count + 
                    I(calculated_host_listings_count^2) + 
                    room_type * log(dist_centro) +
                    macrozone * log(dist_centro),
                  data = albany_distancia)#mais macrozone*log(dist_centro) menos room_type*macrozone
summary(modelo21)
vif(modelo21,type = 'predictor')


# Tabela comparativa: AIC e R² dos modelos 1, 7, 14, 19, 21

modelos_lista <- list(
  modelo1  = modelo1,
  modelo7  = modelo7,
  modelo14 = modelo14,
  modelo19 = modelo19,
  modelo21 = modelo21
)

tabela_comparacao <- data.frame(
  Modelo      = names(modelos_lista),
  R2          = round(sapply(modelos_lista, function(m) summary(m)$r.squared), 4),
  R2_ajustado = round(sapply(modelos_lista, function(m) summary(m)$adj.r.squared), 4),
  AIC         = round(sapply(modelos_lista, AIC), 2)
)

print(tabela_comparacao)
################################################################################

#Verificar os Presupostos#######################################################
par(mfrow=c(2,2))
plot(modelo21)

vif(modelo21,type = 'predictor')#multicolinearidade
mean(residuals(modelo21)) #valor esperado nulo
bptest(modelo21) #Homocedasticidade-não passou
gqtest(modelo21) #homocedasticidade-passou
bgtest(modelo21) #ausência de correlação-Indepêndência-não passou
jarque.bera.test(modelo21$residuals) #Normalidade-não passou


#Pontos influentes

# calcular distância de Cook
cooksd <- cooks.distance(modelo21)
influential <- as.numeric(names(cooksd)[cooksd > 4*mean(cooksd, na.rm=T)])
print(influential)
head(albany_distancia[influential,])

outlierTest(modelo21, data=albany_distancia)

#analisar os outliers
albany_distancia[c("127", "250", "104"), ]


albany_soutliers <- albany_distancia[!rownames(albany_distancia) %in% c("127", "250", "104"), ]
modelo21_soutliers <- lm(log_price ~ availability_365 + 
                           calculated_host_listings_count + 
                           I(calculated_host_listings_count^2) + 
                           room_type * log(dist_centro) + 
                           macrozone * log(dist_centro),
                         data = albany_soutliers)
summary(modelo21_soutliers)
par(mfrow=c(2,2))
plot(modelo21_soutliers)


vif(modelo21_soutliers,type = 'predictor')#multicolinearidade
mean(residuals(modelo21_soutliers)) #valor esperado nulo
bptest(modelo21_soutliers) #Homocedasticidade-não passou
gqtest(modelo21_soutliers) #homocedasticidade-passou
bgtest(modelo21_soutliers) #ausência de correlação-Indepêndência-não passou
jarque.bera.test(modelo21_soutliers$residuals) #Normalidade-não passou


#Resolver a homocedasticidade

N<-length(albany_soutliers$price)

# pesos assumem que a variância aumenta com a posição da observação na base de dados
modelo21_pesos1 <- lm(log_price ~ availability_365 + 
                        calculated_host_listings_count + 
                        I(calculated_host_listings_count^2) + 
                        room_type * log(dist_centro) + 
                        macrozone * log(dist_centro),
                      data = albany_soutliers,
                      weights = 1/((1:N)^0.5))
summary(modelo21_pesos1)
par(mfrow=c(2,2))
plot(modelo21_pesos1)


vif(modelo21_soutliers,type = 'predictor')#multicolinearidade
mean(residuals(modelo21_soutliers)) #valor esperado nulo
bptest(modelo21_pesos1) #Homocedasticidade-passou
gqtest(modelo21_pesos1) #homocedasticidade-passou
bgtest(modelo21_pesos1) #ausência de correlação-Indepêndência-não passou
jarque.bera.test(modelo21_pesos1$residuals) #Normalidade-não passou


#Resolver a auto correlação

coeftest(modelo21_pesos1, vcov = NeweyWest(modelo21_pesos1))

#Resolver a Normalidade

par(mfrow=c(1,1))
# Ver distribuição atual do preço
summary(albany_soutliers$price)
boxplot(albany_soutliers$price, main = "Distribuição do preço")

# Remover outliers do preço via IQR
Q1 <- quantile(albany_soutliers$price, 0.25)
Q3 <- quantile(albany_soutliers$price, 0.75)
IQR_price <- Q3 - Q1

limite_sup <- Q3 + 1.5 * IQR_price
limite_inf <- Q1 - 1.5 * IQR_price

cat("Limite inferior:", limite_inf, "\n")
cat("Limite superior:", limite_sup, "\n")
cat("Observações removidas:", sum(albany_soutliers$price > limite_sup | albany_soutliers$price < limite_inf), "\n")

# Dataset sem outliers de preço
albany_sem_outliers_price <- albany_soutliers[
  albany_soutliers$price >= limite_inf & 
    albany_soutliers$price <= limite_sup, ]
summary(albany_sem_outliers_price)

# Re-estimar o modelo
N2 <- nrow(albany_sem_outliers_price)

modelo21_final <- lm(log_price ~ availability_365 + 
                       calculated_host_listings_count + 
                       I(calculated_host_listings_count^2) + 
                       room_type * log(dist_centro) + 
                       macrozone * log(dist_centro),
                     data = albany_sem_outliers_price,
                     weights = 1/((1:N2)^0.5))

summary(modelo21_final)

# Presupostos
bptest(modelo21_final)
bgtest(modelo21_final)
jarque.bera.test(modelo21_final$residuals)

coeftest(modelo21_final, vcov = NeweyWest(modelo21_final))

# Teste F conjunto para a interação macrozone * log(dist_centro)
modelo_sem_macro_int <- lm(log_price ~ availability_365 + 
                             calculated_host_listings_count + 
                             I(calculated_host_listings_count^2) + 
                             room_type * log(dist_centro),
                           data = albany_sem_outliers_price,
                           weights = 1/((1:N2)^0.5))

anova(modelo_sem_macro_int, modelo21_final)

################################################################################

#Divisão em treino e teste###################################################
set.seed(123) # Para reprodutibilidade

# Dividir albany_sem_outliers_price em 80% treino e 20% teste
n_obs <- nrow(albany_sem_outliers_price)
idx_train <- sample(1:n_obs, size = round(0.8 * n_obs))

train_final <- albany_sem_outliers_price[idx_train, ]
test_final  <- albany_sem_outliers_price[-idx_train, ]

cat("Observações treino:", nrow(train_final), "\n")
cat("Observações teste: ", nrow(test_final), "\n")
################################################################################

#Treino do modelo###############################################################

N_train <- nrow(train_final)

modelo21_train <- lm(log_price ~ availability_365 +
                       calculated_host_listings_count +
                       I(calculated_host_listings_count^2) +
                       room_type * log(dist_centro) +
                       macrozone * log(dist_centro),
                     data    = train_final,
                     weights = 1/((1:N_train)^0.5))

summary(modelo21_train)

# Verificação dos pressupostos (sobre o modelo de treino)
lm.beta(modelo21_train)
vif(modelo21_train, type = 'predictor')     # multicolinearidade
mean(residuals(modelo21_train))             # valor esperado nulo
bptest(modelo21_train)                      # homocedasticidade
gqtest(modelo21_train)                      # homocedasticidade
bgtest(modelo21_train)                      # independência
jarque.bera.test(modelo21_train$residuals)  # normalidade

################################################################################

#Previsão sobre o conjunto de teste#############################################
pred_log_test <- predict(modelo21_train, newdata = test_final)
pred_test     <- exp(pred_log_test)
actual_test   <- test_final$price


# Métricas de avaliação out-of-sample

n_test <- length(actual_test)

MAPE_test <- (1/n_test) * sum(abs((actual_test - pred_test) / actual_test))
RMSE_test <- sqrt(mean((actual_test - pred_test)^2))
MAE_test  <- mean(abs(actual_test - pred_test))
R2_test   <- 1 - sum((actual_test - pred_test)^2) / sum((actual_test - mean(actual_test))^2)

cat("=== MÉTRICAS OUT-OF-SAMPLE (Conjunto de Teste) ===\n")
cat("MAPE:", round(MAPE_test * 100, 2), "%\n")
cat("RMSE:", round(RMSE_test, 4), "\n")
cat("MAE: ", round(MAE_test, 4), "\n")
cat("R²:  ", round(R2_test, 4), "\n")


# Métricas in-sample (para comparação e detecção de overfitting)

pred_train     <- exp(fitted(modelo21_train))
actual_train   <- train_final$price
n_train        <- length(actual_train)

MAPE_train <- (1/n_train) * sum(abs((actual_train - pred_train) / actual_train))
RMSE_train <- sqrt(mean((actual_train - pred_train)^2))
MAE_train  <- mean(abs(actual_train - pred_train))
R2_train   <- summary(modelo21_train)$r.squared

cat("\n=== MÉTRICAS IN-SAMPLE (Conjunto de Treino) ===\n")
cat("MAPE:", round(MAPE_train * 100, 2), "%\n")
cat("RMSE:", round(RMSE_train, 4), "\n")
cat("MAE: ", round(MAE_train, 4), "\n")
cat("R²:  ", round(R2_train, 4), "\n")


# Tabela comparativa entre treino e teste

tabela_metricas <- data.frame(
  Conjunto = c("Treino (in-sample)", "Teste (out-of-sample)"),
  MAPE_pct = round(c(MAPE_train, MAPE_test) * 100, 2),
  RMSE     = round(c(RMSE_train, RMSE_test), 4),
  MAE      = round(c(MAE_train,  MAE_test),  4),
  R2       = round(c(R2_train,   R2_test),   4)
)

print(tabela_metricas)


# Gráfico: Valores reais vs preditos (conjunto de teste)

par(mfrow = c(1,1))
plot(pred_test,
     type  = "b", frame = FALSE, pch = 19, col = "red",
     xlab  = "Observações (Teste)", ylab = "Preço ($)",
     main  = "Previsão vs Real — Conjunto de Teste",
     ylim  = range(c(pred_test, actual_test)))
lines(actual_test,
      pch = 18, col = "blue", type = "b", lty = 2)
legend("topleft",
       legend = c("Predito", "Real"),
       col    = c("red", "blue"),
       lty    = 1:2, cex = 0.8)

################################################################################

#Intrepretação do modelo########################################################
coefs <- coef(modelo21_train)

media_avail <- mean(train_final$availability_365)
media_hlc   <- mean(train_final$calculated_host_listings_count)
media_dist  <- mean(log(train_final$dist_centro))

log_base <- coefs["(Intercept)"] + 
  coefs["availability_365"] * media_avail + 
  coefs["calculated_host_listings_count"] * media_hlc + 
  coefs["I(calculated_host_listings_count^2)"] * media_hlc^2 + 
  coefs["log(dist_centro)"] * media_dist

preco_base <- exp(log_base)
cat("=== PREÇO BASE (Entire home, Core, médias das contínuas) ===\n")
cat("Preço base:", round(preco_base, 2), "$\n")

cat("\n=== ROOM_TYPE ===\n")
preco_pr <- exp(log_base + coefs["room_typePrivate room"])
cat("Preço Entire home:", round(preco_base, 2), "$\n")
cat("Preço Private room:", round(preco_pr, 2), "$\n")
cat("Diferença em dólares:", round(preco_base - preco_pr, 2), "$\n")
cat("Diferença em percentagem:", round((preco_pr/preco_base - 1) * 100, 2), "%\n")

cat("\n=== AVAILABILITY_365 ===\n")
preco_avail_base <- preco_base
preco_avail_30   <- exp(log_base + coefs["availability_365"] * 30)
cat("Preço base (média de", round(media_avail), "dias):", round(preco_avail_base, 2), "$\n")
cat("Preço com +30 dias:", round(preco_avail_30, 2), "$\n")
cat("Diferença +30 dias:", round(preco_avail_base - preco_avail_30, 2), "$\n")

cat("\n=== CALCULATED_HOST_LISTINGS_COUNT ===\n")
b1 <- coefs["calculated_host_listings_count"]
b2 <- coefs["I(calculated_host_listings_count^2)"]
ponto_max <- -b1 / (2 * b2)

hlc_min   <- min(train_final$calculated_host_listings_count)
hlc_max   <- max(train_final$calculated_host_listings_count)

log_hlc <- function(hlc) {
  coefs["(Intercept)"] + 
    coefs["availability_365"] * media_avail + 
    coefs["calculated_host_listings_count"] * hlc + 
    coefs["I(calculated_host_listings_count^2)"] * hlc^2 + 
    coefs["log(dist_centro)"] * media_dist
}

cat("Ponto de máximo:", round(ponto_max, 1), "anúncios\n")
cat("Preço com", hlc_min, "anúncio (mínimo):", round(exp(log_hlc(hlc_min)), 2), "$\n")
cat("Preço com", round(media_hlc, 1), "anúncios (média):", round(exp(log_hlc(media_hlc)), 2), "$\n")
cat("Preço com", round(ponto_max, 1), "anúncios (pico):", round(exp(log_hlc(ponto_max)), 2), "$\n")
cat("Preço com", hlc_max, "anúncios (máximo):", round(exp(log_hlc(hlc_max)), 2), "$\n")
preco_hlc_media  <- exp(log_hlc(media_hlc))
preco_hlc_media1 <- exp(log_hlc(media_hlc + 1))
cat("Efeito de +1 anúncio na média:", round(preco_hlc_media1 - preco_hlc_media, 2), "$\n")

b1 <- coefs["calculated_host_listings_count"]
b2 <- coefs["I(calculated_host_listings_count^2)"]

hlc_seq <- seq(
  min(train_final$calculated_host_listings_count),
  max(train_final$calculated_host_listings_count),
  by = 0.1
)

preco_seq <- exp(
  coefs["(Intercept)"] +
    coefs["availability_365"] * media_avail +
    b1 * hlc_seq +
    b2 * hlc_seq^2 +
    coefs["log(dist_centro)"] * media_dist
)

plot(hlc_seq, preco_seq,
     type  = "l", col = "steelblue", lwd = 2,
     xlab  = "Número de anúncios do anfitrião",
     ylab  = "Preço estimado ($)",
     main  = "Relação entre número de anúncios do anfitrião e preço estimado")
abline(v   = -b1 / (2 * b2), lty = 2, col = "red")
text(x   = -b1 / (2 * b2), 
     y   = min(preco_seq), 
     labels = paste0("Máximo: ", round(-b1 / (2 * b2), 1), " anúncios"),
     col = "red", pos = 4, cex = 0.9)

cat("\n=== DISTÂNCIA AO CENTRO ===\n")
dist_ref <- exp(media_dist)
cat("Distância média de referência:", round(dist_ref, 2), "km\n")
cat("Distância duplicada:", round(dist_ref * 2, 2), "km\n\n")

log_dist <- function(dist, room, macro) {
  b_intercept <- coefs["(Intercept)"]
  b_avail     <- coefs["availability_365"] * media_avail
  b_hlc       <- coefs["calculated_host_listings_count"] * media_hlc +
    coefs["I(calculated_host_listings_count^2)"] * media_hlc^2
  b_logdist   <- coefs["log(dist_centro)"] * log(dist)
  
  b_room <- if (room == "Private") {
    coefs["room_typePrivate room"] +
      coefs["room_typePrivate room:log(dist_centro)"] * log(dist)
  } else 0
  
  b_macro <- if (macro == "Mid") {
    coefs["macrozoneMid"] +
      coefs["log(dist_centro):macrozoneMid"] * log(dist)
  } else if (macro == "Outer") {
    coefs["macrozoneOuter"] +
      coefs["log(dist_centro):macrozoneOuter"] * log(dist)
  } else 0
  
  b_intercept + b_avail + b_hlc + b_logdist + b_room + b_macro
}


# Efeito por room_type (macrozone = Core)
for (room in c("Entire", "Private")) {
  p_ref <- exp(log_dist(dist_ref,     room, "Core"))
  p_dup <- exp(log_dist(dist_ref * 2, room, "Core"))
  cat(room, "- Core\n")
  cat("  Ref:", round(p_ref, 2), "$ | Dup:", round(p_dup, 2), "$ | Dif:", round(p_dup - p_ref, 2), "$\n\n")
}

# Efeito por macrozone (room_type = Entire)
for (macro in c("Core", "Mid", "Outer")) {
  p_ref <- exp(log_dist(dist_ref,     "Entire", macro))
  p_dup <- exp(log_dist(dist_ref * 2, "Entire", macro))
  cat("Entire -", macro, "\n")
  cat("  Ref:", round(p_ref, 2), "$ | Dup:", round(p_dup, 2), "$ | Dif:", round(p_dup - p_ref, 2), "$\n\n")
}
################################################################################

#Coeficientes standardizados####################################################
cat("\n=== COEFICIENTES ESTANDARDIZADOS ===\n")
betas_std <- lm.beta(modelo21_train)$standardized.coefficients
sd_hlc    <- sd(train_final$calculated_host_listings_count)
sd_y      <- sd(train_final$log_price)
sd_logdist <- sd(log(train_final$dist_centro))

beta_hlc_media <- (b1 + 2*b2*media_hlc) * (sd_hlc / sd_y)

b_dist       <- coefs["log(dist_centro)"]
b_dist_pr    <- coefs["log(dist_centro)"] + coefs["room_typePrivate room:log(dist_centro)"]
b_dist_mid   <- coefs["log(dist_centro)"] + coefs["log(dist_centro):macrozoneMid"]
b_dist_outer <- coefs["log(dist_centro)"] + coefs["log(dist_centro):macrozoneOuter"]

tabela_importancia <- data.frame(
  Variavel = c(
    "room_typePrivate room",
    "availability_365",
    "calculated_host_listings_count (média)",
    "dist_centro - Entire home/Core",
    "dist_centro - Private room/Core"
  ),
  Beta_std = round(c(
    betas_std["room_typePrivate room"],
    betas_std["availability_365"],
    beta_hlc_media,
    b_dist    * (sd_logdist / sd_y),
    b_dist_pr * (sd_logdist / sd_y)
  ), 4)
)

tabela_importancia <- tabela_importancia[order(abs(tabela_importancia$Beta_std), decreasing = TRUE), ]
print(tabela_importancia)
################################################################################