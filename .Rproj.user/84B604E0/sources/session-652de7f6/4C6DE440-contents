#download proper packages
library(ggplot2)
library(dplyr)

#download dataframe into df
bacteria_df = read.csv("Original Data/malaria and bacteria 2.csv")

bacteria_df <- sweep(bacteria_df, 1, rowSums(bacteria_df), "/")

# Add pseudocount and apply CLR per sample
bacteria_df <- bacteria_df + 1e-6
bacteria_df  <- t(apply(bacteria_df, 1, clr))
bacteria_df = as.data.frame(bacteria_df)

#basic EDA
nrow(bacteria_df)
ncol(bacteria_df)
"o__Bacteroidales_f__[Paraprevotellaceae]_g__[Prevotella]" %in% colnames(bacteria_df)
head(bacteria_df)
str(bacteria_df)

p_vivax = bacteria_df$Parasitemia_P_vivax
bacteria_df$Parasitemia_P_vivax <- NULL

#apply spearman correlation
spearman_coeff_list = correlated_df_against_var_corr(bacteria_df, p_vivax)
spearman_pvalue_list = correlated_df_against_var_pvalues(bacteria_df, p_vivax)

#order it all up 
spearman_order = order(spearman_coeff_list)
bact_ord_vect = colnames(bacteria_df)[spearman_order]
coeff_ord_vect = spearman_coeff_list[spearman_order]
p_value_ord_vect = spearman_pvalue_list[spearman_order]
p_value_ord_vect = p.adjust(p_value_ord_vect)

#check null hypothesis
null_hypothesis_test = p_value_ord_vect < 0.05
null_hypothesis_test_2 = p_value_ord_vect < 0.1


spearman_coeff_df = data.frame(bacteria = bact_ord_vect, coeff = coeff_ord_vect, p_value = p_value_ord_vect, null = null_hypothesis_test, null2 = null_hypothesis_test_2)
spearman_coeff_df
write.csv(spearman_coeff_df,"Spearman Correlation Results/P. vivax Bacteria.csv", row.names = FALSE)

correlated = spearman_coeff_df[spearman_coeff_df$"null" == TRUE,]
correlated = na.omit(correlated)

correlated_df = select(bacteria_df, all_of(correlated$bacteria))


