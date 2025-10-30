#set the proper working directory
getwd()
setwd("/home/kaixiangloke/R Data/Malaria Data")

#download proper packages
library(ggplot2)
library(dplyr)

#download dataframe into df
bacteria_df = read.csv("malaria data.csv")

#basic EDA
nrow(bacteria_df)
ncol(bacteria_df)
"o__Bacteroidales_f__[Paraprevotellaceae]_g__[Prevotella]" %in% colnames(bacteria_df)

grupo = bacteria_df$Grupo

for (x in 1:length(grupo)){
  if (grupo[x] == "Both" | grupo[x] == "GeohelmnintosPositivos"){
    grupo[x] = 1
  }
  else{
    grupo[x] = 0
  }
}
bacteria_df = bacteria_df[c(67:153)]
colnames(bacteria_df)



#apply spearman correlatiobacteria_df#apply spearman correlation
spearman_coeff_list = correlated_df_against_var_corr(bacteria_df, as.numeric(grupo))
spearman_pvalue_list = correlated_df_against_var_pvalues(bacteria_df, as.numeric(grupo))

#order it all up 
spearman_order = order(spearman_coeff_list)
bact_ord_vect = colnames(bacteria_df)[spearman_order]
coeff_ord_vect = spearman_coeff_list[spearman_order]
p_value_ord_vect = spearman_pvalue_list[spearman_order]

#check null hypothesis
null_hypothesis_test = p_value_ord_vect < 0.05
null_hypothesis_test_2 = p_value_ord_vect < 0.1


spearman_coeff_df = data.frame(bacteria = bact_ord_vect, coeff = coeff_ord_vect, p_value = p_value_ord_vect, null = null_hypothesis_test, null2 = null_hypothesis_test_2)
spearman_coeff_df
write.csv(spearman_coeff_df,"Spearman Correlation Results/P. vivax Bacteria.csv", row.names = FALSE)

correlated = spearman_coeff_df[spearman_coeff_df$"null" == TRUE,]
correlated = na.omit(correlated)

correlated_df = select(bacteria_df, all_of(correlated$bacteria))

"o__Bacteroidales_f__[Paraprevotellaceae]_g__[Prevotella]" %in% colnames(correlated_df)

rm(list=setdiff(ls(), c("correlated", "correlated_df", "p_vivax")))

