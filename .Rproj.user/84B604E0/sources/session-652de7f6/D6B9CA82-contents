#download proper packages
library(ggplot2)
library(dplyr)
library(spls)

#download dataframe into df
bacteria_df = read.csv("Original Data/malaria and bacteria 2.csv")

#basic EDA
nrow(bacteria_df)
ncol(bacteria_df)
head(bacteria_df)
str(bacteria_df)

p_vivax = bacteria_df$Parasitemia_P_vivax
bacteria_df$Parasitemia_P_vivax <- NULL

bacteria_df = select(bacteria_df, -24)

set.seed(16)
X = bacteria_df
Y = p_vivax

eta_seq <- seq(0.1, 0.9, by = 0.1)
K_range <- 1:20

cv_model <- cv.spls(X, Y, K = K_range, eta = eta_seq)

optimal_eta <- cv_model$eta.opt
optimal_K <- cv_model$K.opt

spls_final_model <- spls(X, Y, K = optimal_K, eta = optimal_eta)

print(spls_final_model)

selected_variables = select(bacteria_df, c(B46, B48, B50))


summary(spls_final_model)


