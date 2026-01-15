#Maaslin2 analysis of individual vOTUs
library(Maaslin2)

input_data #a matrix of vOTU abundances. Column: samples, Rows: vOTUs
input_metadata #a dataframe. Column_1: sample, Column_2: group (UC vs. N)

Output <- Maaslin2(
  input_data = input_data, 
  input_metadata = input_metadata,
  output = "/path/to/your/directory", 
  analysis_method = "LM",
  max_significance = 0.05,
  fixed_effects = "group",
  correction = "BH",
  standardize = TRUE,
 )

features <- Output$results
features$qval2=-log10(features_global$qval)

#Volcano plot
library(ggplot2)
ggplot(features, aes(x = coef, y = qval2)) +
  geom_point(aes(color = ifelse(qval > 0.05, "darkgrey",
                                ifelse(coef > 0, "red", "blue")))) +
  scale_color_identity() +
  theme_minimal()+theme_classic() 
