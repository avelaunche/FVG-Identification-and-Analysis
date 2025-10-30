library(ggplot2)
library(corrplot)
library(dplyr)


getwd()
setwd("/home/kaixiangloke/R Data/Malaria Data")

hi = read.csv("Spearman Correlation Results/Bacteria Cytokines.csv")


new = data.frame(number = c(1:46))

for (x in 1:length(unique(hi$bacteria))){
  df = filter(hi, bacteria == unique(hi$bacteria)[x])
  r = df$spearman_coeff
  new = cbind(new, r)
}
new$number = NULL
colnames(new) = unique(hi$bacteria)
new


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
new_cytokine = unique(hi$cytokine)
new_cytokine[c(25, 31, 32, 35, 42)] = c("CXCL10", "IL.10" ,"IFNg", "TGFb", "CCL2")
row.names(new) = new_cytokine
row.names(new1) = new_cytokine

new = data.matrix(new)
new1 = data.matrix(new1)

cytbact1 = new[c("IL.4", "IL.2", "IL.1B", "TNF.a", "IL.17A", "IL.6", "IL.12p70", "IL.8", "CXCL10", "IL.10" ,"IFNg", "TGFb", "CCL2"),]
cytbact2 = new1[c("IL.4", "IL.2", "IL.1B", "TNF.a", "IL.17A", "IL.6", "IL.12p70", "IL.8", "CXCL10", "IL.10" ,"IFNg", "TGFb", "CCL2"),]

rownames(cytbact1) = c("IL-4", "IL-2", "IL-1β", "TNF-α", "IL-17A", "IL-6", "IL-12p70", "IL-8", "IP-10", "IL-10" ,"IFNG", "TGFβ", "CCL2")
rownames(cytbact2) = c("IL-4", "IL-2", "IL-1β", "TNF-α", "IL-17A", "IL-6", "IL-12p70", "IL-8", "IP-10", "IL-10" ,"IFNG", "TGFβ", "CCL2")


corrplot(cytbact1, p.mat = cytbact2, method = "circle" ,col=colorRampPalette(c("blue","white","red"))(200),  insig = "n", tl.cex = 1.5, cl.cex = 1.5, tl.col = "black")

         