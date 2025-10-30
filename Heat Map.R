library(ggplot2)
library(Hmisc)
library(corrplot)
library(dplyr)


getwd()
setwd("/home/kaixiangloke/R Data/Malaria Data")

hi = read.csv("Spearman Correlation Results/Bacteria Cytokines.csv")


filter(hi, bacteria == "B53")
filter(hi, bacteria == "B46")

new = data.frame(number = c(1:46))

for (x in 1:length(unique(hi$bacteria))){
  df = filter(hi, bacteria == unique(hi$bacteria)[x])
  r = df$spearman_coeff
  new = cbind(new, r)
}
new$number = NULL
colnames(new) = unique(hi$bacteria)
new

#new
new1 = data.frame(number = c(1:46))

for (x in 1:length(unique(hi$bacteria))){
  print(hi$bacteria[x])
  df = filter(hi, bacteria == unique(hi$bacteria)[x])
  r = df$p_value
  print(r[1])
  new1 = cbind(new1, r)
}
new1$number = NULL
colnames(new1) = unique(hi$bacteria)
row.names(new) = unique(hi$cytokine)
row.names(new1) = unique(hi$cytokine)

c("IL.4", "IL.2", "IP.10", "IL.1B", "TNF.a", "IL.17A", "IL.6", "X1L.10", "IL.12p70", "IL.8", "TGF.B1", "A_MSP1")

new = data.matrix(new)
new1 = data.matrix(new1)

significance_df <- as.data.frame(new1 < 0.05)
significance_df = data.frame(significance_df)
row.names(significance_df) = rownames(new)

df_selected <- significance_df[apply(significance_df, 1, any), ]

df_selected

selected_rows <- new1[rownames(new1) %in% row.names(df_selected), ]
selected_rows1 <- new[rownames(new) %in% row.names(df_selected), ]


corrplot(selected_rows1, p.mat = selected_rows, method = "circle", insig = 'blank')
  