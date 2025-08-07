library(tidyverse)
library(gmodels)
library(readr)

set.seed(123)

# carregando os dados
liberal_democracy_index <- read_csv2("liberal_democracy_index.csv")
ti_corruption_perception_index <- read_csv2("ti_corruption_perception_index.csv")
women_political_empowerment_index <- read_csv2("women_political_empowerment_index.csv")

#############################################################
## 1. CHI-QUADRADO

CrossTable(ANES2016small$V2Trump, ANES2016small$unionHH, chisq = T)
CrossTable(ANES2016small$V2Trump, ANES2016small$female, chisq = T)

# p < 0.05 = ha associacao significativa

#############################################################
## 2. TESTE T

corruption_data <- ti_corruption_perception_index
names(corruption_data)[1:4] <- c("Entity", "Code", "Year", "Corruption_Index")

corruption_data$Year <- as.numeric(corruption_data$Year)
corruption_data$Corruption_Index <- as.numeric(corruption_data$Corruption_Index)

americas <- corruption_data %>%
  filter(Year == 2022) %>%
  filter(Entity %in% c("United States", "Canada", "Mexico", "Brazil", "Chile", "Argentina")) %>%
  filter(!is.na(Corruption_Index)) %>%
  mutate(Regiao = ifelse(Entity %in% c("United States", "Canada", "Mexico"), 
                         "Norte", "Sul"))

ggplot(americas, aes(x = Regiao, y = Corruption_Index)) +
  geom_boxplot() +
  labs(title = "Indice de Corrupcao por Regiao",
       x = "Regiao", y = "Indice")

t.test(Corruption_Index ~ Regiao, data = americas)

americas %>%
  group_by(Regiao) %>%
  summarise(media = mean(Corruption_Index),
            desvio = sd(Corruption_Index),
            n = n())

#############################################################
## 3. CORRELACAO 

democracy_data <- liberal_democracy_index
women_data <- women_political_empowerment_index

names(democracy_data)[1:4] <- c("Entity", "Code", "Year", "Democracy_Index")
names(women_data)[1:4] <- c("Entity", "Code", "Year", "Women_Index")

democracy_data$Year <- as.numeric(democracy_data$Year)
democracy_data$Democracy_Index <- as.numeric(democracy_data$Democracy_Index)
women_data$Year <- as.numeric(women_data$Year)
women_data$Women_Index <- as.numeric(women_data$Women_Index)

dados_2022 <- merge(democracy_data[democracy_data$Year == 2022, c("Entity", "Democracy_Index")], 
                    women_data[women_data$Year == 2022, c("Entity", "Women_Index")], 
                    by = "Entity")

dados_2022 <- dados_2022[complete.cases(dados_2022),]

plot(dados_2022$Democracy_Index, dados_2022$Women_Index,
     xlab = "Indice de Democracia", ylab = "Empoderamento Feminino",
     main = "Correlacao: Democracia vs Empoderamento Feminino",
     pch = 19, col = "blue")

cor.test(dados_2022$Democracy_Index, dados_2022$Women_Index)

#############################################################
## 4. REGRESSAO LINEAR

modelo <- lm(Women_Index ~ Democracy_Index, data = dados_2022)
summary(modelo)

plot(dados_2022$Democracy_Index, dados_2022$Women_Index,
     xlab = "Indice de Democracia", ylab = "Empoderamento Feminino",
     main = "Regressao Linear",
     pch = 19, col = "blue")
abline(modelo, col = "red", lwd = 2)

# r-quadrado mostra o quanto o modelo explica da variacao
