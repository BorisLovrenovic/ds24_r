library(readxl)
library(dplyr)
library(ggplot2)


blocket_data <- read_excel("data_insamling_volvo_blocket.xlsx", sheet = "Datainsamling")

head(blocket_data)
str(blocket_data)
summary(blocket_data)

colSums(is.na(blocket_data))

boxplot(blocket_data$Försäljningspris, main = "Prisfördelning")

table(blocket_data$Modell)

### Städning

blocket_data$Motorstorlek <- as.numeric(blocket_data$Motorstorlek)

cat("Antal saknade värden per kolumn:\n")
colSums(is.na(blocket_data))

blocket_data_clean <- blocket_data %>%
  filter(Försäljningspris >= 10000 & Försäljningspris <= 1000000)

blocket_data_clean <- blocket_data_clean %>%
  filter(Modellår <= 2024)

blocket_data_clean <- blocket_data_clean %>%
  filter(!is.na(Miltal) & !is.na(Modellår) & !is.na(Hästkrafter))

cat("\nAntal bilar efter städning:", nrow(blocket_data_clean), "\n")
cat("Antal bilar borttagna:", nrow(blocket_data) - nrow(blocket_data_clean), "\n")

summary(blocket_data_clean$Försäljningspris)
boxplot(blocket_data_clean$Försäljningspris, main = "Ny prisfördelning")

### Analys - regressionsmodell

model_data <- blocket_data_clean %>%
  select(Försäljningspris, Miltal, Modellår, Hästkrafter, Växellåda, Bränsle)

head(model_data)

model1 <- lm(Försäljningspris ~ Miltal + Modellår + Hästkrafter, 
             data = model_data)

summary(model1)

par(mfrow = c(2, 2))  # Skapa 2x2 rutnät av plottar
plot(model1)
par(mfrow = c(1, 1))  # Återställ till en plot

### Ladda in scb data

scb_data <- read_excel("TK1001AB_20251001-232118.xlsx", sheet = "TK1001AB", skip = 1)

head(scb_data, 10)
names(scb_data)