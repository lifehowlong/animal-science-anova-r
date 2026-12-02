library(readxl)
library(purrr)
library(dplyr)
library(broom)
library(tidyr)
library(writexl)
library(emmeans)
library(multcomp)
library(agricolae)
library(tibble)

data <- read_excel("C:/Users/94296/Desktop/R与word/一般统计/Example.xlsx") #指定exccel表格


# 自动读取组别及其顺序,再给组赋予因子形式 以及因子的水平
data[["Group"]] <- factor(
  data[["Group"]],levels = unique(data[["Group"]])
)

contrasts(data[["Group"]]) <- contr.poly(nlevels(data[["Group"]]))  #每组的对比系数的设置  系数进行后续的线性和二次检验

print(data[["Group"]])


# -------------------------------------------------------------------------


# -------------------------------------------------------------------------


table_1 <- c("指标1", "指标2", "指标3", "指标4","指标5", "指标6") # 手动定义表内封装的指标类
#table_2 <- c("指标5", "指标6")  

P_results <- map_dfr(table_1, function(x) {     #循环自定义的函数，并逐行叠加
  
  
  model <- aov(
    reformulate("Group", response = x),  #Group是自变量，response = x是指标为因变量
    data = data
  )
###########################################################进行多重比较


  
  #################合并SEM的计算
  # 提取实际参与分析的数据
  model_data <- model.frame(model)
  
  # 计算各组样本量
  n <- table(model_data$Group)
  
  # 计算MSE
  MSE <- deviance(model) / df.residual(model)
  
  # 计算SEM
  SEM <- sqrt(MSE / as.numeric(n[1]))
  
 
  #######################################P值的计算,一次以及二次

  P_part <- tidy(model) %>%
    filter(term == "Group") %>%   #filter筛选行但是默认保留第一行的表头
    transmute(                    #创造新列
      Indicator = x,
      SEM = .env$SEM,
      P_value = p.value,
      # 线性效应P值
      Linear_P = coef(summary.lm(model))["Group.L", "Pr(>|t|)"],
      
      # 二次效应P值
      Quadratic_P = coef(summary.lm(model))["Group.Q", "Pr(>|t|)"]
    )
 
  
  ###########################################mean计算
  Mean_part<- data %>%
    group_by(Group) %>%
    summarise(
      Mean = mean(.data[[x]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      Indicator = x,
      .before = 1
    ) %>%
    pivot_wider(
      id_cols = Indicator,
      names_from = Group,
      values_from = Mean
    )
  
 ###############################################  
  Final_part <- left_join(
    Mean_part,
    P_part,
    by = "Indicator"
  )
})


###############################################################
alpha_values <- c(0.05, 0.01)  #两个Duncan法检验的水平

Letter_results <- map(alpha_values, function(alpha) {
  map_dfr(table_1, function(x) {
    
    model <- aov(
      reformulate("Group", response = x),
      data = data
    )
    
    # Duncan 多重比较
    duncan_result <- agricolae::duncan.test(
      model,
      "Group",
      alpha = alpha,
      group = TRUE
    )
    
      result <- duncan_result$groups %>%
      as.data.frame() %>%
      rownames_to_column("Group") %>%
      mutate(
      Group = factor(
        Group,
        levels = levels(data[["Group"]])
      ),
      groups = trimws(as.character(groups)),
      groups = if (alpha == 0.01) toupper(groups) else tolower(groups)
    )%>% arrange(Group) %>%       # 真正执行排序
        dplyr::select(groups) %>%
        as.matrix() %>%
        t()
      colnames(result) <- levels(data[["Group"]])
      
      rownames(result) <- NULL
      
      as.data.frame(result) %>%
        mutate(
          Indicator = x,
          .before = 1 )
      
    })
  
})
names(Letter_results) <- c(
  "Duncan_0.05",
  "Duncan_0.01"
)

###################################################################################


write_xlsx(
  x = list(
    "统计结果" = P_results,
    "Duncan_0.05" = Letter_results[["Duncan_0.05"]],
    "Duncan_0.01" = Letter_results[["Duncan_0.01"]]
  ),
  path = "C:/Users/94296/Desktop/R与word/一般统计/统计结果.xlsx"
)

