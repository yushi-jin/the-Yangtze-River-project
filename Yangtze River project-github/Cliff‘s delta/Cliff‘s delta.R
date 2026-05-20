
#导入数据
library(effsize)
library(coin)
library(broom)
library(dplyr)
library(rms)
library(ggplot2)
library(gridExtra)
set.seed(123)
data_can <- as.data.frame(read.csv(file="data1.csv",header = T))
data_tox <- as.data.frame(read.csv(file="data2.csv",header = T))
A <- cbind(data_tox,data_can)
A <- na.omit(A)
colnames(A)
#数据分组
High<-list()
Low<-list()
for(i in 1:8){
  High[[i]]<-A[A[,i]>1.5,9:39]
  Low[[i]]<-A[A[,i]<=1.5,9:39]
}

#循环检验
dir.create("pic", showWarnings = FALSE)
results <- data.frame(
  col_31 = character(),
  col_8 = character(),
  delta = numeric(),
  lower = numeric(),
  upper = numeric(),
  magnitude = numeric(),
  final_p = numeric(),
  final_z = numeric(),
  stringsAsFactors = FALSE
)
for(i in 1:8){
  delta_forest_data <- data.frame()
  for(j in 1:31){
    group1 <- High[[i]][,j]
    group2 <- Low[[i]][,j]
    data_df <- data.frame(
      value = c(group1, group2),
      group = factor(rep(c("High", "Low"), c(length(group1), length(group2))))
    )
    x <- data_can[,j]
    y <- data_tox[,i]
    
    d <- cliff.delta(group1, group2)
    perm <- independence_test(value ~ group, data = data_df, 
                              distribution = approximate(nresample = 10000))
    final_p <- as.numeric(pvalue(perm))      
    final_z <- as.numeric(statistic(perm))
    
    results <- rbind(results, data.frame(
      col_31 = colnames(data_can)[j],
      col_8 = colnames(data_tox)[i],
      delta = d$estimate,
      lower = d$conf.int[1],
      upper = d$conf.int[2],
      magnitude = d$magnitude,
      final_p = final_p,
      final_z = final_z
    ))
    delta_forest_data <- rbind(delta_forest_data, data.frame(
      comparison = colnames(data_can)[j],
      delta = d$estimate,
      lower_ci = d$conf.int[1],
      upper_ci = d$conf.int[2],
      p_value = final_p,
      magnitude = d$magnitude,
      stringsAsFactors = FALSE
    ))
    
    p_forest <- ggplot(delta_forest_data, aes(x = delta, y = comparison)) +
      geom_vline(xintercept = 0, color = "black", linewidth = 1) +
      geom_vline(xintercept = c(-0.147, 0.147), color = "gray50", linetype = "dashed") +
      geom_vline(xintercept = c(-0.33, 0.33), color = "#3480B8", linetype = "dashed", alpha = 0.5) +
      geom_vline(xintercept = c(-0.474, 0.474), color = "#C82423", linetype = "dashed", alpha = 0.5) +
      geom_errorbarh(aes(xmin = lower_ci, xmax = upper_ci), 
                     height = 0.2, color = "gray50", linewidth = 1.5) +
      geom_point(aes(color = magnitude, size = -log10(p_value)), 
                 shape = 19, alpha = 0.8) +
      scale_color_manual(values = c("negligible" = "gray50", 
                                    "small" = "#C2BDDE",
                                    "medium" = "#3480B8",
                                    "large" = "#C82423")) +
      labs(title = paste(colnames(data_tox)[i]),
           x = "Cliff's Delta", y = " ") +
      theme_classic(base_size = 24) +
      theme(panel.border = element_rect(colour = "black", fill = NA, linewidth = 1.5),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            axis.text = element_text(size = 24,face = 1,colour = "black",family = "Arial"),
            axis.title = element_text(size = 22,face = 1,colour = "black",family = "Arial"),
            plot.background = element_rect(fill = "white", color = NA),
            panel.background = element_rect(fill = "white", color = NA),
            legend.position = "right",
            legend.box = "vertical")
    # 保存森林图
    ggsave(filename = paste0("pic/forestPlot_", 
                             colnames(data_tox)[i], ".svg"),
           plot = p_forest,
           width = 8, height = max(12, nrow(delta_forest_data) * 0.3),
           dpi = 600)
  }
}
results<-as.data.frame(results)
