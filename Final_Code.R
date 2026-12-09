install.packages("readxl", type = "binary")
library(readxl)

df <- read_excel(file.choose())

head(df)
dim(df)
names(df)

colnames(df) <- c("Run", "Hook", "Tension", "Stop", "Obs")

df$Hook <- factor(df$Hook,
                  levels = c(1, 5),
                  labels = c("low", "high"))

df$Tension <- factor(df$Tension,
                  levels = c(1, 4),
                  labels = c("low", "high"))

df$Stop <- factor(df$Stop,
                  levels = c(1, 6),
                  labels = c("low", "high"))

print(df)
colSums(is.na(df))

model <- aov(Obs ~ Hook * Tension * Stop, data = df)

summary(model)

#Calculate the LSD model (ChatGPT assistance)

alpha <- 0.05
n <- 32

MSE <- deviance(model) / df.residual(model)

DFE <- df.residual(model)

tcrit <- qt(1 - alpha/2, DFE)

LSD <- tcrit *sqrt((2 * MSE) / n)

print(LSD)

Hook_means <- tapply(df$Obs, df$Hook, mean)
Tension_means <- tapply(df$Obs, df$Tension, mean)
Stop_means <- tapply(df$Obs, df$Stop, mean)

print(Hook_means)
print(Tension_means)
print(Stop_means)

Hook_diff <- abs(diff(Hook_means))
Tension_diff <- abs(diff(Tension_means))
Stop_diff <- abs(diff(Stop_means))

results <- data.frame(
  Factor = c("Hook", "Tension", "Stop"),
  Difference = c(Hook_diff, Tension_diff, Stop_diff),
  LSD = LSD
)

results$Significant <- ifelse(
  results$Difference > LSD,
  "Yes", "No"
)

print(results)