\
# install.packages("tidymodels")
rm(list = ls())
  library(tidymodels)
  source("tidyfuncs4reg.R")
  # 多核并行
  library(doParallel)
  registerDoParallel(
    makePSOCKcluster(
      max(1, (parallel::detectCores(logical = F))-1)
    )
  )
  ###################################################################
  # 读取数据
  # file.choose()
  Boston <- readr::read_csv(" ")
  colnames(Boston)
  # 修正变量类型
  # 将分类变量转换为factor
  
  # 删除无关变量在此处进行
  # Boston$ID <- NULL
  # 删除含有缺失值的样本在此处进行，填充缺失值在后面
  # Boston <- na.omit(Boston)
  # Boston <- Boston %>%
  #   drop_na(chas)
  # 数据概况
  skimr::skim(Boston)
  #############################################################
  # 数据拆分
  set.seed(42)
  
  
  datasplit <- 
    initial_split(Boston, prop = 0.80, strata = Pielou, breaks = 10)
  
  library(doParallel)
  cl <- makePSOCKcluster(max(1, parallel::detectCores(logical = FALSE) - 1))  # 保留1个核心给系统
  registerDoParallel(cl)
  # 在贝叶斯优化完成后关闭并行
  on.exit(stopCluster(cl))  # 确保脚本结束时释放资源 
  # 继续原有流程
  traindata <- training(datasplit) %>% sample_n(nrow(.))
  testdata <- testing(datasplit) %>% sample_n(nrow(.)) 
  # 重抽样设定-5折交叉验证
  set.seed(42)
  folds <- vfold_cv(traindata, v = 5, strata = Pielou, breaks = 10)
  folds
  # 数据预处理配方
  datarecipe_rf <- recipe(formula = Pielou ~ ., traindata)
  datarecipe_rf
  # 设定模型
  model_rf <- rand_forest(
    mode = "regression",
    engine = "randomForest", 
    mtry = tune(),
    trees = 500L,
    min_n = tune()
  ) %>%
    set_args(importance = T)
  model_rf
  # workflow
  wk_rf <- 
    workflow() %>%
    add_recipe(datarecipe_rf) %>%
    add_model(model_rf)
  wk_rf
  #############################################################

  
  ############################  超参数寻优2选1-网格搜索
  param_rf <- model_rf %>%
    extract_parameter_set_dials() %>%
    update(mtry = mtry(c(2, 10)),
           min_n = min_n(c(13, 25)))
  # 贝叶斯优化超参数
  set.seed(42)
  tune_rf <- wk_rf %>%
    tune_bayes(
      resamples = folds,
      initial = 10,
      iter = 50,
      param_info = param_rf,
      metrics = metricset_reg,
      control = control_bayes(save_pred = T, 
                              verbose = T, 
                              no_improve = 10,
                              uncertain = 5,
                              parallel_over = "everything",
                              save_workflow = T)
    )
  ########################  超参数寻优结束
  # 交叉验证结果
  eval_tune_rf <- tune_rf %>%
    collect_metrics()
  eval_tune_rf
  # 图示
  # autoplot(tune_rf)
  eval_tune_rf %>% 
    filter(.metric == "rmse") %>%
    plotly::plot_ly(
      type = 'parcoords',
      line = list(color = ~mean, colorscale = 'Jet', showscale = T),
      dimensions = list(
        list(label = 'mtry', values = ~mtry),
        list(label = 'min_n', values = ~min_n)
      )
    ) %>%
    plotly::layout(title = "RF HPO Guided by RMSE",
                   font = list(family = "serif"))
  # 经过交叉验证得到的最优超参数
  hpbest_rf <- tune_rf %>%
    select_best(metric = "rmse")
  hpbest_rf
  # 采用最优超参数组合训练最终模型
  set.seed(42)
  final_rf <- wk_rf %>%
    finalize_workflow(hpbest_rf) %>%
    fit(traindata)
  final_rf
  #############################################################
  # 应用模型-预测训练集
  predtrain_rf <- eval4reg(
    model = final_rf, 
    dataset = traindata, 
    yname = "Pielou", 
    modelname = "RF", 
    datasetname = "traindata",
    type4p = "hex"
  )
  predtrain_rf$prediction
  predtrain_rf$metrics
  predtrain_rf$plot
  predtrain_rf$plot4in1
  # 应用模型-预测测试集
  predtest_rf <- eval4reg(
    model = final_rf, 
    dataset = testdata, 
    yname = "Pielou", 
    modelname = "RF", 
    datasetname = "testdata",
    type4p = "hex"
  )
  predtest_rf$prediction
  predtest_rf$metrics
  predtest_rf$plot
  predtest_rf$plot4in1

#################################################################
# 预测新样本
# file.choose()
newBoston <- readr::read_csv("2025.7.15.csv")
# 修正变量类型-将分类变量转换为factor
#for(i in c(1, 5)){
  #newBoston[[i]] <- factor(newBoston[[i]])
#}
# 删除无关变量在此处进行
# newBoston$ID <- NULL
# 删除含有缺失值的样本在此处进行，填充缺失值在后面
# newBoston <- na.omit(newBoston)
# newBoston <- newBoston %>%
#   drop_na(chas)
predresult <- newBoston %>%
  bind_cols(predict(final_rf, new_data = newBoston))
readr::write_excel_csv(predresult, "随机森林回归预测结果+3.csv")
# 评估指标
#prednew_rf <- eval4reg(
  #model = final_rf, 
  #dataset = newBoston, 
  #yname = ".pred", 
  #modelname = "RF", 
  #datasetname = "newBoston",
 # type4p = "hex"
#)
#prednew_rf$prediction
#prednew_rf$metrics
#prednew_rf$plot
#prednew_rf$plot4in1
#################################################################
# 自变量数据集
traindatax <- traindata %>%
  dplyr::select(-Pielou)
# 分类型、连续型自变量名称
catvars <- getcategory(traindatax)
convars <- getcontinuous(traindatax)
# 提取最终的算法模型
final_rf2 <- final_rf %>%
  extract_fit_engine()
final_rf2
# 随机森林树的棵树与误差演变
plot(final_rf2, 
     las = 1, 
     main = "随机森林树的棵树与误差演变", 
     family = "serif")
# 变量重要性
randomForest::importance(final_rf2)
randomForest::varImpPlot(
  final_rf2, 
  main = "varimpplot",
  family = "serif"
)
randomForest::varImpPlot(
  final_rf2,
  main = "varimpplot", 
  type = 1, 
  family = "serif"
)
randomForest::varImpPlot(
  final_rf2, 
  main = "varimpplot", 
  type = 2, 
  family = "serif"
)
# 偏依赖图
randomForest::partialPlot(
  final_rf2, 
  pred.data = as.data.frame(traindatax), 
  x.var = lstat, # 某个自变量名称
  las = 1,
  family = "serif"  
)
###################################### shap分析
shapresult_rf <- shap4reg(
  finalmodel = final_rf,
  predfunc = function(model, newdata){
    predict(model, newdata) %>% pull()
  },
  datax = traindatax,
  datay = traindata$Pielou,
  yname = "Pielou",
  flname = catvars,
  lxname = convars,
  plotname = c(catvars, convars)
)
# shap变量重要性图
shapresult_rf$shapvipplot

# 正确路径：shapresult_rf$shapley$shapley_values
shap_matrix <- shapresult_rf$shapley$shapley_values  # 20484样本×37特征的矩阵


# 导出SHAP值矩阵到CSV文件
write.csv(shap_matrix, "global_shap_values_matrix.csv", row.names = FALSE)
# 创建样本ID-经纬度查找表
coord_lookup <- data.frame(
  Sample_ID = 1:nrow(traindata),  # 必须与SHAP矩阵行顺序完全一致！
  Longitude = traindata$Longitude,
  Latitude = traindata$Latitude
)

# 保存这个查找表
write.csv(coord_lookup, "sample_coordinates_lookup.csv", row.names = FALSE)



# 转换为数据框并添加样本ID（可选）
shap_df <- as.data.frame(shap_matrix)
rownames(shap_df) <- paste0("Sample_", 1:nrow(shap_df))  # 添加行名

# 查看前5行
head(shap_df[, 1:5], 5)

feature_values <- shapresult_rf$shapley$feature_values  # 与SHAP矩阵对应的特征实际值
head(feature_values[, 1:5])

# 直接提取预计算的VIP数据（37个特征的重要性排序）
vip_table <- shapresult_rf$shapvip  # 或 shapresult_rf$shapvip_unity

# 保存为CSV
write.csv(vip_table, "shap_feature_importance.csv", row.names = FALSE)

# shap蜜蜂图
shapresult_rf$shapplot
# 单样本预测分解
shap41 <- shapviz::shapviz(
  shapresult_rf$shapley,
  X = traindatax
)
shapviz::sv_force(shap41, row_id = 1) +  # 训练集第1个样本
  theme(text = element_text(family = "serif"))
shapviz::sv_waterfall(shap41, row_id = 1) +  # 训练集第1个样本
  theme(text = element_text(family = "serif"))
# 所有分类变量的shap图示
shapresult_rf$shapplotd_facet
shapresult_rf$shapplotd_one
# 所有连续变量的shap图示
shapresult_rf$shapplotc_facet
shapresult_rf$shapplotc_one
shapresult_rf$shapplotc_one2
# 单变量shap图示
sdplot(shapresult_rf, "abcd", "medv")
sdplot(shapresult_rf, "lstat", "medv")
# 所有变量一张图-分类变量独热编码
# shap变量重要性条形图
shapresult_rf$shapvipplot_unity
# shap蜜蜂图
shapresult_rf$shapplot_unity
# shap变量重要性条形图+shap蜜蜂图
shapplotplus(shapresult_rf,
             plotname = c(catvars, convars),
             bottomxstart = -11,
             bottomxstop = 20,
             topxrange = 4)
#################################################################
# shap交互作用
unify_rf <- treeshap::randomForest.unify(
  final_rf2,
  traindata
)
set.seed(42)
treeshap_rf <- treeshap::treeshap(
  unify_rf, 
  traindatax,
  interactions = T
)
shapley2 <- shapviz::shapviz(
  treeshap_rf,
  X = traindatax
)
# 所有变量，横轴对应shap
shapviz::sv_interaction(
  shapley2,
  max_display = ncol(traindatax)
)
# 指定变量，y轴对应shap interaction
shapviz::sv_dependence(
  shapley2, 
  v = c("lstat", "rm"),
  color_var = c("ptratio", "crim"),
  interactions = T
)
# 指定变量，颜色对应shap interaction
shapviz::sv_dependence2D(
  shapley2, 
  x = c("lstat", "rm"),
  y = c("ptratio", "crim"),
  interactions = T
)
#################################################################
# 学习曲线
lcN <- 
  floor(seq(nrow(traindata)%/%2, nrow(traindata), length = 10))
lcresult_rf <- data.frame()
for (i in lcN) {
  # i=188
  set.seed(i)
  traindatai <- traindata[sample(nrow(traindata), i), ]
  i_rf <-  wk_rf %>%
    finalize_workflow(hpbest_rf) %>%
    fit(traindatai)
  predtrain_i_rf <- traindatai %>%
    dplyr::select(medv) %>%
    bind_cols(predict(i_rf, new_data = traindatai)) %>%
    yardstick::rmse(truth = medv, estimate = .pred) %>%
    mutate(datasetname = paste("traindata", i, sep = "-"))
  predtest_i_rf <- testdata %>%
    dplyr::select(medv) %>%
    bind_cols(predict(i_rf, new_data = testdata)) %>%
    yardstick::rmse(truth = medv, estimate = .pred) %>%
    mutate(datasetname = paste("testdata", i, sep = "-"))
  predi <- bind_rows(predtrain_i_rf, predtest_i_rf)
  lcresult_rf <- rbind(lcresult_rf, predi)
  print(i)
}
# 图示
lcresult_rf %>%
  separate(datasetname, into = c("dataset", "N"), sep = "-") %>%
  mutate(N = as.numeric(N),
         dataset = forcats::as_factor(dataset)) %>%
  ggplot(aes(x = N, y = .estimate, color = dataset)) +
  geom_point() +
  geom_smooth(se = F, method = 'loess', formula = 'y ~ x') +
  scale_y_continuous(limits = c(0, 10)) +
  labs(x = "Samples in traindata", y = "RMSE", color = "") +
  theme_bw() +
  theme(legend.position = "inside",
        legend.justification = c(1,0),
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.grid = element_blank(),
        text = element_text(family = "serif"))



#################################################################
# 提取模型引擎
final_rf2 <- final_rf %>% extract_fit_engine()

# 定义预测函数
pred_function <- function(model, newdata) {
  predict(model, newdata) %>% pull()
}

# 设置分块大小
chunk_size <- 10000  # 根据内存调整块大小
n_total <- nrow(newBoston)
n_chunks <- ceiling(n_total / chunk_size)

# 初始化列表存储分块结果
shap_chunks <- list()

cat("开始分块计算SHAP值...\n")
for (i in 1:n_chunks) {
  # 计算当前块的索引范围
  start_idx <- (i - 1) * chunk_size + 1
  end_idx <- min(i * chunk_size, n_total)
  
  cat("处理第", i, "块, 行号:", start_idx, "到", end_idx, "\n")
  
  # 提取当前数据块
  chunk_data <- newBoston[start_idx:end_idx, ]
  chunk_pred <- predresult$.pred[start_idx:end_idx]
  
  # 计算当前块的SHAP值
  shap_chunk <- shap4reg(
    finalmodel = final_rf,
    predfunc = pred_function,
    datax = chunk_data,
    datay = chunk_pred,
    yname = "Predicted_Pielou",
    flname = catvars,
    lxname = convars,
    plotname = c(catvars, convars)
  )
  
  # 保存当前块的SHAP值
  shap_chunks[[i]] <- shap_chunk$shapley$shapley_values
  
  # 清理内存
  rm(chunk_data, chunk_pred, shap_chunk)
  gc()
}

# 合并所有分块结果
shap_matrix_new <- do.call(rbind, shap_chunks)

# 保存结果
write.csv(shap_matrix_new, "new_data_shap_values_matrix.csv", row.names = FALSE)


# 读取SHAP值文件（使用data.table提高大文件读取速度）
library(data.table)
shap_data <- fread("new_data_shap_values_matrix.csv")

# 创建分类映射列表
category_mapping <- list(
  "Temperature" = c("Bio1", "Bio10", "Bio11", "Bio2", "Bio3", "Bio4", "Bio5", 
                    "Bio6", "Bio7", "Bio8", "Bio9"),
  "Rain" = c("Bio12", "Bio13", "Bio14", "Bio15", "Bio16", "Bio17", "Bio18", "Bio19"),
  "Soil_physical" = c("Aridity.Index", "Bulk.Density", "Clay.Content",
                      "Evapotranspiration", "pH", "Sand.Content", 
                      "Silt.Content", "Soil.Moisture", "Soil.Temperature"),
  "Soil_chemical" = c("Soil.Organic.Carbon", "Soil.Respiration", 
                      "Total.Nitrogen", "Total.Phosphorus", "Total.Potassium"),
  "Nitrogen" = c("N"),
  "Wind" = c("Wind"),
  "Space" = c("Elevation")
)

# 检查实际存在的列
available_columns <- colnames(shap_data)
existing_categories <- list()

for(category in names(category_mapping)) {
  existing_cols <- category_mapping[[category]][category_mapping[[category]] %in% available_columns]
  if(length(existing_cols) > 0) {
    existing_categories[[category]] <- existing_cols
  }
}

# 首先将所有SHAP值转换为绝对值
shap_data_abs <- copy(shap_data)
for(col in names(shap_data_abs)) {
  shap_data_abs[, (col) := abs(get(col))]
}

# 按类别计算SHAP值绝对值的总和
# 使用安全的函数来处理可能不存在的列
safe_rowSums <- function(data, cols) {
  if(length(cols) == 0) return(rep(0, nrow(data)))
  if(!all(cols %in% names(data))) {
    missing_cols <- setdiff(cols, names(data))
    warning("以下列不存在: ", paste(missing_cols, collapse = ", "))
    cols <- intersect(cols, names(data))
  }
  if(length(cols) == 0) return(rep(0, nrow(data)))
  rowSums(data[, cols, with = FALSE], na.rm = TRUE)
}

# 只计算分类总和（不包含原始SHAP值）
category_sums_only <- data.table(
  Temperature_SHAP = safe_rowSums(shap_data, existing_categories[["Temperature"]]),
  Rain_SHAP = safe_rowSums(shap_data, existing_categories[["Rain"]]),
  Soil_physical_SHAP = safe_rowSums(shap_data, existing_categories[["Soil_physical"]]),
  Soil_chemical_SHAP = safe_rowSums(shap_data, existing_categories[["Soil_chemical"]]),
  Nitrogen_SHAP = safe_rowSums(shap_data, existing_categories[["Nitrogen"]]),
  Wind_SHAP = safe_rowSums(shap_data, existing_categories[["Wind"]]),
  Space_SHAP = safe_rowSums(shap_data, existing_categories[["Space"]])
)

xy_columns <- newBoston[, c("x", "y")]  # 提取x和y列

# 将xy列添加到分类总和数据中
category_sums_with_xy <- cbind(xy_columns, category_sums_only)
# 找出每行最大值对应的列名和数值
max_info <- apply(category_sums_only, 1, function(row) {
  max_value <- max(row, na.rm = TRUE)
  max_index <- which.max(row)
  max_category <- names(category_sums_only)[max_index]
  return(c(max_value = max_value, max_category = max_category))
})

# 转置结果
max_info <- as.data.frame(t(max_info))

# 将最大值信息添加到数据中
category_sums_with_xy$max_shap_value <- as.numeric(max_info$max_value)
category_sums_with_xy$max_shap_category <- max_info$max_category

# 根据分类名称生成对应的数字编码
category_codes <- c(
  "Temperature_SHAP" = 1,
  "Rain_SHAP" = 2,
  "Soil_physical_SHAP" = 3,
  "Soil_chemical_SHAP" = 4,
  "Nitrogen_SHAP" = 5,
  "Wind_SHAP" = 6,
  "Space_SHAP" = 7
)

# 添加数字编码列
category_sums_with_xy$max_category_code <- category_codes[category_sums_with_xy$max_shap_category]

# 保存结果
fwrite(category_sums_with_xy, "category_shap_sums_with_xy_and_max.csv")

category_sums_with_xy <- readr::read_csv("category_shap_sums_with_xy_and_max.csv")
category_counts <- table(category_sums_with_xy$max_category_code)

# 定义分类名称映射
category_names <- c("1" = "Temperature", 
                    "2" = "Rain",
                    "3" = "Soil_physical", 
                    "4" = "Soil_chemical",
                    "5" = "Nitrogen",
                    "6" = "Wind", 
                    "7" = "Space")

# 显示统计结果
cat("各分类作为最大值的次数统计:\n")
total_count <- nrow(category_sums_with_xy)

for(code in 1:7) {
  code_char <- as.character(code)
  count <- ifelse(code_char %in% names(category_counts), 
                  category_counts[code_char], 0)
  percentage <- round((count / total_count) * 100, 2)
  cat(paste0(code, " = ", category_names[code_char], ": ", count, "个 (", percentage, "%)\n"))
}

cat("\n总计: ", total_count, "个样本\n")
