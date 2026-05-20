
library("plspm")
library("semPlot")
library("ggplot2")
B<-read.csv("data-plspm.csv",header=F)
colnames(B)
B<-na.omit(B)
B<-B[,1:27]
inner_model <- matrix(c(0,0,0,0,0,
                        0,0,0,0,0,
                        1,1,0,0,0,
                        1,1,1,0,0,
                        1,1,1,1,0), 
                      nrow = 5, ncol = 5, byrow = TRUE)
colnames(inner_model) <- rownames(inner_model) <- c("sampling_site","weather","Water_quantity", "water_quality","pathway_activation")
outer_model <- list(
  sampling_site = c("longitude","latitude","build_up_rate","forest_rate"),
  weather = c("temperature","windspeed","pressure","precipitation"),
  Water_quantity =c("depth","Qmax"),
  water_quality= c("DO","Conductivity","Turbidity","CODMn","NH3","TP","TN","watertemprature","pH"),
  pathway_activation = c("BER","DDS","DRR","HR","MMR","NER","NHEJ","TLS")
)
modes <- c("A", "A", "A","A","A")
plspm_model <- plspm(B, inner_model, outer_model, modes, boot.val = TRUE, br = 999)
plspm_model$inner_summary
summary(plspm_model)
loadings <- as.data.frame(plspm_model$outer_model)
path_coeff <- plspm_model$path_coefs
path_df <- as.data.frame(as.table(as.matrix(path_coeff)))
