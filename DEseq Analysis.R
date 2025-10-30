library(vsn)
library(ashr)
library(apeglm)
library(BiocManager)
library(DESeq2)
library(tximport)
library(dplyr)
library(ggplot2)

getwd()
setwd("/home/kaixiangloke/R Data/Malaria Data")

sample_counts = read.csv("count data.csv")
sample_info = read.csv("info data.csv")
malaria = read.csv("malaria data.csv")
codes = read.csv("metadata.csv")

colnames(malaria)

codes_sample = select(codes, c("CODIGO", "Sample.name"))
condition = "o__Bacteroidales_f__.Paraprevotellaceae._g__.Prevotella."
#condition = "Parasitemia_P_vivax"
#condition = "X1L.10"

malaria_codes = select(malaria, c("CODIGO", all_of(condition), "Grupo"))

colnames(malaria_codes) = c("CODIGO", "condition", "Grupo")


malaria_codes = filter(malaria_codes, Grupo == "MalariaPositivos")

codes_sample$condition = NA

for (x in 1:nrow(malaria_codes)) {
  condition = malaria_codes$condition[x]
  
  codigo = malaria_codes$CODIGO[x]
  codes_sample$condition[codes_sample$CODIGO == codigo] = condition
  
}

codes_sample = na.omit(codes_sample)

sample_info
codes_sample

merge = merge(sample_info, codes_sample, by = "Sample.name")
merge
sample_info = merge
sample_info = sample_info[,c(2,5)]
sample_info

sample_counts = sample_counts[, 1:34]
colnames(sample_info) = c("title", "p_vivax")

sample_counts

sample_info


head(sample_counts)
sample_counts_matrix = as.matrix(sample_counts[,-1])

row.names(sample_counts_matrix) = sample_counts$X
sample_counts_matrix

head(sample_counts_matrix)


sample_info


dds = DESeqDataSetFromMatrix(countData = sample_counts_matrix,
                                    colData = sample_info,
                                    design = ~ p_vivax)

dds = DESeq(dds)

vsd <- vst(dds, blind=FALSE)

pcaData <- plotPCA(vsd, intgroup=c(, "type"), returnData=TRUE)
head(assay(vsd), 3)
meanSdPlot(assay(vsd))
res
df <- plotPCA(vsd, intgroup=c("p_vivax"),returnData=T)

ggplot(df,aes(PC2,p_vivax)) + geom_point()


resultsNames(dds)
res <- results(dds, name= "p_vivax")

res$pvalue[is.na(res$pvalue)] = 1

resLFC <- lfcShrink(dds, coef="p_vivax", type="ashr")

resOrdered <- res[order(res$pvalue),]
head(resOrdered$padj)
head(resOrdered$pvalue)

summary(res)

resOrdered$padj
resOrdered$pvalue

sum(res$pvalue < 0.01, na.rm=TRUE)

