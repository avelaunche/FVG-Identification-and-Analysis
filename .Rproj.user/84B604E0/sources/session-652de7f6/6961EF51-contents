library(ggplot2)
library(dplyr)

#download dataframe into df
bacteria_df = read.csv("Original Data/Bacteria and Clinical Data.csv")

cor.test(bacteria_df$o__Bacteroidales_f__.Paraprevotellaceae._g__.Prevotella., cytokine_data$X1L.10, method = "spearman")
cor.test(correlated_df$B46, cytokine_log <- cytokine_data$X1L.10, method = "spearman")
cor.test(correlated_df$B46, cytokine_log <- log1p(cytokine_data$X1L.10), method = "spearman")


cytokine_data = select(bacteria_df, 27:39)

cytokine_data = dplyr::select(cytokine_data, - MCP.1)

cytokine_data[is.na(cytokine_data)] <- 0


colnames(cytokine_data)
str(cytokine_data)

test = correlated_df[, 1]

correlated_df$B46

cor.test(correlated_df$B46, cytokine_data$X1L.10)

test = as.list(test)
test = as.numeric(test)
spearman_coeff_list = correlated_df_against_var_corr(cytokine_data, as.numeric(test))
spearman_pvalue_list = correlated_df_against_var_pvalues(cytokine_data, test)
bacteria = colnames(correlated_df)[1]
correlation_df_cytokines  = data.frame(cytokine = colnames(cytokine_data), spearman_coeff = spearman_coeff_list, p_value = spearman_pvalue_list, bacteria)

for (x in 2:ncol(correlated_df)){
  test = (correlated_df[, x])
  test = as.list(test)
  test = as.numeric(test)
  spearman_coeff_list = correlated_df_against_var_corr(cytokine_data, as.numeric(test))
  spearman_pvalue_list = correlated_df_against_var_pvalues(cytokine_data, test)
  spearman_pvalue_list = p.adjust(spearman_pvalue_list, method = "BH")
  bacteria = colnames(correlated_df)[x]
  corr_df_cyto = data.frame(cytokine = colnames(cytokine_data), spearman_coeff = spearman_coeff_list, p_value = spearman_pvalue_list, bacteria)
  correlation_df_cytokines = rbind(correlation_df_cytokines, corr_df_cyto)
}


rm(corr_df_cyto)
correlation_df_cytokines = mutate(correlation_df_cytokines, null_hypothesis = p_value < 0.05)
filter(correlation_df_cytokines, bacteria == "B46")

write.csv(correlation_df_cytokines,"Spearman Correlation Results/Bacteria Cytokines.csv", row.names = FALSE)

corr_df_cyto_nullT = correlation_df_cytokines[correlation_df_cytokines$null_hypothesis,]
nrow(corr_df_cyto_nullT)

corr_df_cyto_nullT
