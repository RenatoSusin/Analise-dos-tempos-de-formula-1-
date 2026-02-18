library(readxl)
library(dplyr)
library(tidyverse)
LapTimes<- read.csv("~/Downloads/lap_times.csv")

Construtores <- read_excel("Downloads/Dataset Trabalho.xlsx")

PitStop <- read_excel("Downloads/Dataset Trabalho.xlsx", 
                      +     sheet = "PitStop ")

Qualificação <- read_excel("Downloads/Dataset Trabalho.xlsx", 
                           +     sheet = "Quali ")

Corridas <- read_excel("Downloads/Dataset Trabalho.xlsx", 
                       +     sheet = "Corridas")
Pilotos <- read_excel("Downloads/Dataset Trabalho-2.xlsx", 
                     +     sheet = "PIlotos")
Quali <- read_excel("Downloads/Dataset Trabalho-4.xlsx", 
                    +     sheet = "Quali ")


CompleteData <- CompleteData%>%
  filter(Equipe != "Haas")
### Incluindo a coluna pilotos no Data Frame LapTimes

colnames(Pilotos)[1] <- "DriverId"
colnames(LapTimes)[2] <- "DriverId"
colnames(LapTimes)[1] <- "RaceId"

LapTimes <- merge(LapTimes, Pilotos, by = "DriverId" , all.x = TRUE)


### Excluindo até 2010v (corrida 820)


LapTimes <- LapTimes%>%
  filter(RaceId >820)

### Mesmo processo com o PitStop 


colnames(PitStop)[2] <- "DriverId"
colnames(PitStop)[1] <- "RaceId"



PitStop <- merge(PitStop, Pilotos, by = "DriverId" , all.x = TRUE)


### Excluindo até 2010 (corrida 820)


PitStop <- PitStop%>%
  filter(RaceId >820)


# Calcular a média dos tempos de volta por piloto e corrida
mean_laps <- LapTimes %>%
  group_by(RaceId, DriverId) %>%
  summarise(mean_lap_time = mean(milliseconds, na.rm = TRUE))

# Calcular a média dos tempos de pit stop por piloto e corrida
mean_pitstops <- PitStop %>%
  group_by(RaceId, DriverId) %>%
  summarise(mean_pitstop_time = mean(milliseconds, na.rm = TRUE))


### Unir os datasets

meanPsLp <- merge(mean_pitstops,mean_laps, by = c("DriverId", "RaceId") , all.x = TRUE)


#### Filtrar os dados úteis dos outros conjuntos para inseri-los no dataset de médias


Pilotos <- Pilotos %>% select(1,6,8)
Corridas <- Corridas %>% select(1,2,4,5)  
Construtores <- Construtores [,-5]

Quali <- Quali%>% select(1,2,3,4,6,10,14,18)


colnames(Quali)[6] <- "Q1"
colnames(Quali)[7] <- "Q2"
colnames(Quali)[8] <- "Q3"
colnames(Quali)[2] <- "RaceId"
colnames(Quali)[3] <- "DriverId"

colnames(Corridas)[1] <- "RaceId"
Quali <- Quali%>%
  mutate(mediaq = rowMeans(select(.,Q1,Q2,Q3),na.rm= TRUE))

#### Transformar tudo para segundo
meanPsLp$mean_pitstop_time <- meanPsLp$mean_pitstop_time/1000
meanPsLp$mean_lap_time <- meanPsLp$mean_lap_time/1000


LapTimes <- merge(LapTimes, Pilotos, by = "DriverId" , all.x = TRUE)
meanPsLp <- merge(meanPsLp, Pilotos, by = "DriverId", all.x = TRUE )


DadosCombinados <- merge(meanPsLp, Quali, by = c("DriverId","RaceId"), all.x = TRUE )
DadosCombindaos <- merge(DadosCombinados, Corridas, by = "RaceId", all.x = TRUE)

CompleteData <- merge(DadosCombindaos, Construtores, by = "constructorId", all.x = TRUE)


CompleteData <- CompleteData%>%
  select(1,2,3,4,5,9,13,14,15,16,17)

CompleteData <- na.omit(CompleteData)



### Corrigindo os nomes das equioes

CompleteData$constructorRef <- gsub("ferrari", "Ferrari", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("mclaren", "McLaren", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("aston_martin", "Aston Martin", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("force_india", "Aston Martin", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("racing_point", "Aston Martin", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("alfa", "Sauber", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("sauber", "Sauber", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("alphatauri", "Racing Bulls", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("alpine", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("haas", "Haas", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("lotus_f1", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("lotus_racing", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("mercedes", "Mercedes", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("rb", "Racing Bulls", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("red_bull", "Red Bull", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("renault", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("toro_rosso", "Racing Bulls", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("lotus_f1", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("williams", "Williams", CompleteData$constructorRef, ignore.case = TRUE)
CompleteData$constructorRef <- gsub("Alpine Alpine Renault", "Alpine Renault", CompleteData$constructorRef, ignore.case = TRUE)
colnames(CompleteData)[11] = "Equipe"


CompleteData <- CompleteData%>%
  filter(!(constructorRef %in% c("manor", "hrt", "marussia", "caterham", "virgin")))


TemposVolta <- merge(LapTimes, CompleteData, by = "DriverId" )
### Criando alguns gráficos para brincar

### Boxplot para tempo médio de pitstop por equipe

ggplot(CompleteData, aes(x = reorder(Equipe,mean_pitstop_time), y = mean_pitstop_time, colour = Equipe))+
  geom_boxplot()+
  labs(x = "Equipe", y = "Tempo de PitStop (em segundos)", title = "Boxplot: Tempo de PitStop por Equipe")+
  theme_minimal()+
  theme(legend.position = "none")


### Boxplot para tempo médio de classificação por equipe

ggplot(CompleteData, aes(x = reorder(Equipe, mediaq), y = mediaq, color = Equipe)) +
  geom_boxplot() +
  labs(x = "Equipe", y = "Tempo de volta (em segundos)",
       title = "Boxplot: Tempo de Classificação por Equipe")+
  theme_minimal()+
  theme(legend.position = "none")



###Gráfico de dispersão

ggplot(CompleteData, aes(x = mean_lap_time, y =mean_pitstop_time, color = Equipe))+
  geom_point(size = 2)+
  labs(x = "Tempo de Volta (em segundos) ", y = "Tempo de PitStop (em segundos)", title = "Gráfico de Tempo médio de PitStop por Tempo Médio de Volta")+
  theme_minimal()+
  theme(legend.position = "right")

# Boxplot para tempo médio de pitstop por equipe
ggplot(CompleteData, aes(x = reorder(Equipe, mean_pitstop_time), y = mean_pitstop_time, colour = Equipe)) +
  geom_boxplot() +
  labs(x = "Equipe", y = "Tempo de PitStop (em segundos)", title = "Boxplot: Tempo de PitStop por Equipe") +
  theme_minimal() +
  theme(legend.position = "none")

# Boxplot para tempo médio de volta por equipe
ggplot(CompleteData, aes(x = reorder(Equipe, mean_lap_time), y = mean_lap_time, color = Equipe)) +
  geom_boxplot() +
  labs(x = "Equipe", y = "Tempo de Volta (em segundos)", title = "Boxplot: Tempo de Volta por Equipe") +
  theme_minimal() +
  theme(legend.position = "none")

# Gráfico de dispersão: tempo de volta vs tempo de pitstop
ggplot(CompleteData, aes(x = mean_lap_time, y = mean_pitstop_time, color = Equipe)) +
  geom_point(size = 2) +
  labs(x = "Tempo de Volta (em segundos)", y = "Tempo de PitStop (em segundos)", title = "Gráfico de Tempo médio de PitStop por Tempo Médio de Volta") +
  theme_minimal() +
  theme(legend.position = "right")




# Carregar pacotes necessários
install.packages("ggplot2")  # Execute apenas se ainda não estiver instalado
library(ggplot2)

### Cor

QL <- cor(y = CompleteData$mediaq, x = CompleteData$mean_lap_time)
LP <- cor(y = CompleteData$mean_pitstop_time, x = CompleteData$mean_lap_time)

# Filtrar apenas as colunas relevantes do dataframe CompleteData

data_kmeans <- CompleteData[, c(4,5,7)]

# Remover linhas com valores ausentes
data_kmeans <- na.omit(data_kmeans)

# Definir o número de clusters (k)
set.seed(123)  
k <- 2  

# Executar K-means
kmeans_result <- kmeans(data_kmeans, centers = k)

# Adicionar os resultados do K-means ao dataframe original
CompleteData$cluster <- as.factor(kmeans_result$cluster)

# Visualizar os clusters
ggplot(CompleteData, aes(x = mean_lap_time, y = mean_pitstop_time, color = cluster)) +
  geom_point(size = 3) +
  labs(title = "K-means Clustering por Equipe",
       x = "Tempo Médio de Pit Stop",
       y = "Tempo Médio de Volta") +
  theme_minimal() +
  geom_text(aes(label = Equipe), vjust = 1.5, hjust = 1.5)  # Ajuste 'Equipe' para o nome da coluna correspondente


# Contar as ocorrências
resultado <- CompleteData %>%
  group_by(Equipe, cluster) %>%
  summarise(ocorrencias = n(), .groups = 'drop')

# Criar o gráfico de barras
ggplot(resultado, aes(x = Equipe, y = ocorrencias, fill = cluster)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Ocorrências de Equipes por Cluster",
       x = "Equipe",
       y = "Ocorrências") +
  theme_minimal()



# Definir o número máximo de clusters a serem testados
max_k <- 10
set.seed(123)

# Inicializar um vetor para armazenar os Silhouette Scores
silhouette_scores <- numeric(max_k)

for (k in 2:max_k) {
  # Dividir os dados em treinamento e validação
  train_indices <- sample(1:nrow(data_kmeans), size = 0.7 * nrow(data_kmeans))
  train_data <- data_kmeans[train_indices, ]
  valid_data <- data_kmeans[-train_indices, ]
  
  # Executar K-means no conjunto de treinamento
  kmeans_result <- kmeans(train_data, centers = k)
  
  # Calcular o Silhouette Score no conjunto de validação
  valid_clusters <- kmeans(valid_data, centers = k)$cluster
  silhouette_score <- silhouette(valid_clusters, dist(valid_data))
  
  # Armazenar a média do Silhouette Score
  silhouette_scores[k] <- mean(silhouette_score[, 3])
}

# Visualizar os resultados
plot(2:max_k, silhouette_scores[2:max_k], type = "b",
     xlab = "Número de Clusters (k)",
     ylab = "Silhouette Score",
     main = "Silhouette Score por Número de Clusters")





#### Análise de cluster não foi eficiente para a o estudo

### PCA

# Selecionar apenas as variáveis numéricas relevantes do dataframe CompleteData
data_pca <- CompleteData[, c("mean_pitstop_time", "mean_lap_time", "position", "mediaq")]

# Remover linhas com valores ausentes
data_pca <- na.omit(data_pca)

# Normalizar os dados
data_matrix <- scale(data_pca)

# Executar PCA
pca_result <- prcomp(data_matrix, center = TRUE, scale. = TRUE)
summary(pca_result)
# Resumo da PCA para variância explicada
variance_explained <- summary(pca_result)$importance[2, ]  # Proporção da variância
variance_explained
# Gráfico da variância explicada
ggplot(data.frame(PC = 1:length(variance_explained), Variance = variance_explained),
       aes(x = PC, y = Variance)) +
  geom_bar(stat = "identity") +
  labs(title = "Variância Explicada pelos Componentes Principais",
       x = "Componentes Principais",
       y = "Variância Explicada") +
  theme_minimal()

# Calcular a variância acumulada
cumulative_variance <- cumsum(variance_explained)
cumulative_variance
# Gráfico da variância acumulada
ggplot(data.frame(PC = 1:length(cumulative_variance), CumulativeVariance = cumulative_variance),
       aes(x = PC, y = CumulativeVariance)) +
  geom_line() +
  geom_point() +
  labs(title = "Variância Acumulada dos Componentes Principais",
       x = "Componentes Principais",
       y = "Variância Acumulada") +
  theme_minimal()

# Definir o número de PCs a manter (por exemplo, até 95% da variância acumulada)
num_pcs_to_keep <- which(cumulative_variance >= 0.95)[1]

# Exibir o número de componentes principais selecionados
num_pcs_to_keep


loadings <- pca_result$rotation

print(loadings)

ggbiplot(pca_result, scale = 0, labels = "PC1", "PC2", groups = country_vector) + theme_minimal()

# Plotar o biplot dos dois primeiros componentes principais (PC1 e PC2)
ggbiplot(pca_result, scale = 0, choices = c(1, 2), groups = CompleteData$Equipe) +
  theme_minimal() +
  labs(title = "Biplot dos Componentes Principais (PC1 e PC2)",
       x = "Componente Principal 1",
       y = "Componente Principal 2") +
  theme(legend.position = "right")  # Para exibir a legenda ao lado




### LASSO e Ridge

# Instalar e carregar pacotes necessários
install.packages("glmnet")  # Execute apenas se ainda não estiver instalado
library(glmnet)

# Preparar os dados
# Defina a variável dependente e as independentes
Y <- CompleteData$mean_pitstop_time  
X <- as.matrix(CompleteData[, c("mean_lap_time", "position", "mediaq")])  

# Regressão Lasso
# Ajustar o modelo Lasso
ajuste_lasso <- glmnet(x = X, y = Y, alpha = 1)

# Obter lambda ótimo via validação cruzada
set.seed(555)
validacaoCruzada_lasso <- cv.glmnet(x = X, y = Y, alpha = 1)
lambda_otimo_lasso <- validacaoCruzada_lasso$lambda.min
print(paste("Lambda ótimo para Lasso:", lambda_otimo_lasso))

# Gráfico do erro quadrático médio em função de log(lambda)
plot(validacaoCruzada_lasso)

# Coeficientes correspondentes ao lambda ótimo
coeficientes_lasso <- coefficients(ajuste_lasso, s = lambda_otimo_lasso)
print("Coeficientes Lasso:")
print(coeficientes_lasso)

# Regressão Ridge
# Ajustar o modelo Ridge
ajuste_ridge <- glmnet(x = X, y = Y, alpha = 0)

# Obter lambda ótimo via validação cruzada
set.seed(555)
validacaoCruzada_ridge <- cv.glmnet(x = X, y = Y, alpha = 0)
lambda_otimo_ridge <- validacaoCruzada_ridge$lambda.min
print(paste("Lambda ótimo para Ridge:", lambda_otimo_ridge))

# Gráfico do erro quadrático médio em função de log(lambda)
plot(validacaoCruzada_ridge)

# Coeficientes correspondentes ao lambda ótimo
coeficientes_ridge <- coefficients(ajuste_ridge, s = lambda_otimo_ridge)
print("Coeficientes Ridge:")
print(coeficientes_ridge)

# Valores preditos
# Preditos para o lambda ótimo
yhat_lasso <- predict(ajuste_lasso, s = lambda_otimo_lasso, newx = X)
plot(Y, main = "Valores Reais vs. Preditos - Lasso", xlab = "Observações", ylab = "Valores")
points(yhat_lasso, col = "red", pch = 20)

yhat_ridge <- predict(ajuste_ridge, s = lambda_otimo_ridge, newx = X)
plot(Y, main = "Valores Reais vs. Preditos - Ridge", xlab = "Observações", ylab = "Valores")
points(yhat_ridge, col = "red", pch = 20)


#### Calcular o RMSE para determinar o melhor modelo 

# Função para calcular o RMSE
rmse <- function(y_real, y_predito) {
  sqrt(mean((y_real - y_predito)^2))
}

# Calcular o RMSE para o modelo Lasso
rmse_lasso <- rmse(Y, yhat_lasso)
print(paste("RMSE do modelo Lasso:", rmse_lasso))

# Calcular o RMSE para o modelo Ridge
rmse_ridge <- rmse(Y, yhat_ridge)
print(paste("RMSE do modelo Ridge:", rmse_ridge))

#### Calculo de regressão linear simples para verificar o RMSE

# Ajustar o modelo de regressão linear simples
ajuste_lm <- lm(mean_pitstop_time ~ mean_lap_time + position + mediaq, data = CompleteData)

# Exibir o resumo do modelo
summary(ajuste_lm)

# Predições do modelo de regressão linear
yhat_lm <- predict(ajuste_lm, newdata = CompleteData)

# Função para calcular o RMSE
rmse <- function(y_real, y_predito) {
  sqrt(mean((y_real - y_predito)^2))
}

# Calcular o RMSE para o modelo de regressão linear
rmse_lm <- rmse(CompleteData$mean_pitstop_time, yhat_lm)
print(paste("RMSE do modelo de Regressão Linear:", rmse_lm))


summary(ajuste_lm)





#### Random Forest pois Ridge e Lasso não foi suficiente


install.packages("randomForest")
library(randomForest)

###Ajustar o modelo para a regressão


set.seed(123)
rf_model <- randomForest(x=X, y = Y, ntree = 500, importance = TRUE)

print(rf_model)
importance(rf_model)


varImpPlot(rf_model)


predicoes_rf <- predict(rf_model, X)

## calculando RMSE

rmse_rf <- sqrt(mean((Y - predicoes_rf)^2))
print(paste("RMSE do Random Forest : ", rmse_rf))
