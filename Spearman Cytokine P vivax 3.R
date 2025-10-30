corr_df_cyto_nullT$cytokine

p_values = c()
rho = c()

for (x in 1:length(corr_df_cyto_nullT$cytokine)){
  print(x)
  hi = corr_df_cyto_nullT$cytokine[x]
  print(hi)
  res = (cor.test(p_vivax, as.numeric(cytokine_data[,hi]), method = "spearman", exact = FALSE))
  p_values = c(p_values, res$p.value)
  rho = c(rho, res$estimate)
  print(res$p.value)
  print(res$estimate)
  print(res$p.value < 0.05)
}

p_values
rho

correlation_cytokines_pvivax = data.frame(cytokine = corr_df_cyto_nullT$cytokine, rho, p_values)
correlation_cytokines_pvivax = mutate(correlation_cytokines_pvivax, null_hypothesis = p_values < 0.05)
correlation_cytokines_pvivax
write.csv(correlation_cytokines_pvivax,"Spearman Correlation Results/P. vivax Cytokines.csv", row.names = FALSE)
correlation_cytokines_pvivax

corr_df_cyto_nullT

