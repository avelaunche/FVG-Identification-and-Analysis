correlated_df_against_var_corr = function(df, var){
  spearman_coeff_list = c()
  for (y in 1:(ncol(df))){
    res <- cor.test(as.vector(clr(df[,as.numeric(y)])), var, method = "spearman", exact = FALSE)
    spearman_coeff_list = c(spearman_coeff_list, res$estimate)
  }
  return(spearman_coeff_list)
}

correlated_df_against_var_pvalues = function(df, var){
  spearman_pvalue_list = c()
  for (y in 1:(ncol(df))){
    res <- cor.test(as.vector(clr(df[,as.numeric(y)])), var, method = "spearman", exact = FALSE)
    spearman_pvalue_list = c(spearman_pvalue_list, res$p.value)
  }
  return(spearman_pvalue_list)
}
