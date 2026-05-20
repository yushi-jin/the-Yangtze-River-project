library(mgcv)
A<-read.csv("data-gam.csv",
            header = T)
colnames(A)
data<-A[,20:58]
remove_outliers_iqr <- function(df, column, multiplier = 3) {
  Q1 <- quantile(df[[column]], 0.25, na.rm = TRUE)
  Q3 <- quantile(df[[column]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - multiplier * IQR
  upper <- Q3 + multiplier * IQR
  df[df[[column]] >= lower & df[[column]] <= upper, ]
}
results<-list()
fitted<-list()
for (i in 1:31){
  for (j in 1:8){
    y<-data[,(8+i)]
    x<-data[,j]
    df<-data.frame(cbind(x,y))
    gam_model <- gam(y ~ s(x,bs = "cr", k = 5), 
                 data = df, 
                 method = "REML")
    gam_results<-list(summary(gam_model)$p.table[,4],summary(gam_model)$s.table[,4],summary(gam_model)$r.sq,summary(gam_model)$dev.expl)
    results<-append(results,gam_results)
    fitted_values = fitted(gam_model)
    fitted<-append(fitted,fitted_values)
  }
}
summary(gam_model)
values <- unlist(fitted)
fit_matrix <- matrix(values, nrow = 254, ncol = 248, byrow = FALSE)
write.csv(fit_matrix,file = "gam-fit-matrix.csv")
values_results <- unlist(results)
results_matrix <- matrix(values_results, nrow = 248, ncol = 4, byrow = TRUE)
write.csv(results_matrix,file="gam-results.csv")
print(summary(gam_model))
