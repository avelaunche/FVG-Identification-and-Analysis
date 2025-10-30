#load the data in
#packages should have been loaded in SPLS 1
cytokine_data = read.csv("Original Data/Bacteria and Clinical Data.csv")

#the last columns are just bacteria data which we already analyzed in SPLS 1
cytokine_data = select(cytokine_data, 1:51)
#select data with only numberic 
cytokine_data = select(cytokine_data, colnames(cytokine_data)[sapply(cytokine_data, is.numeric)])
#these columns are useless
cytokine_data = select(cytokine_data, -c(1, 45))
#this is p. vivax which we already analyzed
cytokine_data = select(cytokine_data, -23)

#replace NAs with 0. I'm pretty sure the creators substituted NA when there were no results ie. 0
is.na(cytokine_data)
cytokine_data[is.na(cytokine_data)] <- 0

#last check on the data
colnames(cytokine_data)
str(cytokine_data)

#start building model by setting parameters to test
eta_seq <- seq(0.1, 0.9, by = 0.1)
K_range <- 1:20

#set data 
X = cytokine_data
Y = selected_variables


#find optimal parameters
#B46
cv_model <- cv.spls(X, Y$B46, K = K_range, eta = eta_seq)
optimal_eta <- cv_model$eta.opt
optimal_K <- cv_model$K.opt
spls_final_model <- spls(X, Y$B46, K = optimal_K, eta = optimal_eta)
print(spls_final_model)

#B48
cv_model <- cv.spls(X, Y$B48, K = K_range, eta = eta_seq)
optimal_eta <- cv_model$eta.opt
optimal_K <- cv_model$K.opt
spls_final_model <- spls(X, Y$B50, K = optimal_K, eta = optimal_eta)
print(spls_final_model)

#B50
cv_model <- cv.spls(X, Y$B46, K = K_range, eta = eta_seq)
optimal_eta <- cv_model$eta.opt
optimal_K <- cv_model$K.opt
spls_final_model <- spls(X, Y$B50, K = optimal_K, eta = optimal_eta)
coef_spls <- coef(spls_final_model)

print(spls_final_model)

#selected variables
cv_model <- cv.spls(X, Y, K = K_range, eta = eta_seq)
optimal_eta <- cv_model$eta.opt
optimal_K <- cv_model$K.opt
spls_final_model <- spls(X, Y, K = optimal_K, eta = optimal_eta)
print(spls_final_model)

