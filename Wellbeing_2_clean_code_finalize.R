#!/usr/bin/env Rscript
# Resolve project paths without personal absolute paths.
.wellbeing_script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.wellbeing_script_dir <- if (length(.wellbeing_script_arg)) {
  dirname(normalizePath(sub("^--file=", "", .wellbeing_script_arg[[1]])))
} else {
  getwd()
}
.wellbeing_code_dir <- normalizePath(
  Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_script_dir),
  winslash = "/", mustWork = FALSE
)
.wellbeing_data_dir <- normalizePath(
  Sys.getenv("WELLBEING_DATA_DIR", unset = file.path(.wellbeing_code_dir, "data")),
  winslash = "/", mustWork = FALSE
)
dir.create(file.path(.wellbeing_code_dir, "work"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(.wellbeing_code_dir, "results"), recursive = TRUE, showWarnings = FALSE)

# Prepare raw records, construct/code variables, and finalize datasets.

# =============================================================================
# Section 1: prepare_raw_4087.R
# =============================================================================
suppressPackageStartupMessages({
  library(readxl)
})

raw_path <- file.path(.wellbeing_data_dir, "总数据30505.xlsx")
id_path <- file.path(.wellbeing_code_dir, "work", "selected_ids_4087.csv")
out_path <- file.path(.wellbeing_code_dir, "work", "raw_4087.rds")

ids <- read.csv(id_path, stringsAsFactors = FALSE, check.names = FALSE)$original_id
raw <- read_excel(raw_path, sheet = "Sheet1", col_types = "text")
raw <- as.data.frame(raw, check.names = FALSE, stringsAsFactors = FALSE)

id_col <- names(raw)[grepl("序号|编号|ID", names(raw))][1]
keep <- as.character(raw[[id_col]]) %in% as.character(ids)
raw <- raw[keep, , drop = FALSE]

dob_col <- names(raw)[grepl("206、请输入您的出生日期", names(raw))][1]
dob_serial <- suppressWarnings(as.numeric(raw[[dob_col]]))
birth_date <- as.Date(dob_serial, origin = "1899-12-30")
birth_year <- as.integer(format(birth_date, "%Y"))
raw$Age2022 <- 2022L - birth_year

saveRDS(raw, out_path)
cat("Rows:", nrow(raw), "Columns:", ncol(raw), "\n")
cat("Unique IDs:", length(unique(raw[[id_col]])), "\n")
cat("Age range:", paste(range(raw$Age2022), collapse = "-"), "\n")

# =============================================================================
# Section 2: Variable_Generation_Code_4087_corrected.R
# =============================================================================
# 安装并加载必要的包
library(readxl)
library(dplyr)
library(stringr)
library(openxlsx)

# Lubridate is not available in the local runtime; this is the only
# lubridate helper used by the original script.
days <- function(x) x * 86400

# 读取文件
file_path <- file.path(.wellbeing_code_dir, "work", "raw_4087.rds")

# 读取第一个工作表
df <- readRDS(file_path)

# 查看数据基本信息
glimpse(df)      # 查看每列类型和预览
summary(df)      # 统计摘要
head(df)         # 前6行
# 方法：使用grep查找包含"性别"的列
gender_col <- grep("性别", names(df), value = TRUE)
cat("\n找到的性别列名：", gender_col, "\n")

# 同时查找序号列（如果也需要）
id_col <- grep("序号|编号|ID", names(df), value = TRUE, ignore.case = TRUE)
cat("找到的序号列名：", id_col, "\n\n")

# 创建clean_data
# 如果有序号列，同时提取序号列；如果没有，只提取性别列
if (length(id_col) > 0) {
  clean_data <- df %>%
    select(
      NO = all_of(id_col[1]),           # 序号列重命名为NO
      gender = all_of(gender_col[1])    # 性别列重命名为gender
    ) %>%
    mutate(gender = case_when(
      gender == "男" ~ 0,
      gender == "女" ~ 1,
      TRUE ~ NA_real_
    ))
} else {
  clean_data <- df %>%
    select(gender = all_of(gender_col[1])) %>%
    mutate(gender = case_when(
      gender == "男" ~ 0,
      gender == "女" ~ 1,
      TRUE ~ NA_real_
    ))
}

# 查看结果
cat("\nclean_data前6行：\n")
print(head(clean_data))

cat("\n性别编码分布（0=男, 1=女）：\n")
print(table(clean_data$gender, useNA = "ifany"))

cat("\n数据维度：", nrow(clean_data), "行,", ncol(clean_data), "列\n")
cat("列名：", paste(names(clean_data), collapse = ", "), "\n")

##年龄
age_col <- grep("Age2022", names(df), value = TRUE, fixed = TRUE)
cat("\n年龄列：", age_col[1], "\n")
# 准备年龄数据，使用"原始序号"进行匹配
age_data <- df %>%
  select(
    原始序号 = `原始序号`,    # 原始序号列
    age = all_of(age_col[1])   # Age2022重命名为age
  )

# 按原始序号匹配，将年龄合并到clean_data（clean_data中的NO对应原始序号）
clean_data <- clean_data %>%
  left_join(age_data, by = c("NO" = "原始序号"))

# 查看结果
head(clean_data[c("NO", "age")])
summary(clean_data$age)
##Region
# 更精确的省份提取方法
# 加载必要的包
library(dplyr)
library(stringr)

# 定义省份分类（使用简称）
eastern_provinces <- c("北京", "天津", "河北", "上海", "江苏",
                       "浙江", "福建", "山东", "广东", "海南")

central_provinces <- c("山西", "安徽", "江西", "河南", "湖北", "湖南")

western_provinces <- c("内蒙古", "广西", "重庆", "四川", "贵州", "云南",
                       "西藏", "陕西", "甘肃", "青海", "宁夏", "新疆")

northeast_provinces <- c("辽宁", "吉林", "黑龙江")

# 查找居住地列
residence_col <- grep("居住地|地址", names(df), value = TRUE)[1]
cat("找到的居住地列名：", residence_col, "\n")

# 重新提取省份并编码
clean_data <- clean_data %>%
  mutate(
    # 从地址中提取省份
    province = str_extract(df[[residence_col]],
                           paste(c(eastern_provinces, central_provinces,
                                   western_provinces, northeast_provinces),
                                 collapse = "|")),
    
    # 根据省份编码区域
    region = case_when(
      province %in% eastern_provinces ~ 0,    # 东部
      province %in% central_provinces ~ 1,    # 中部
      province %in% western_provinces ~ 2,    # 西部
      province %in% northeast_provinces ~ 3,  # 东北
      TRUE ~ NA_real_
    ),
    
    # 添加区域标签
    region_label = case_when(
      region == 0 ~ "Eastern China (East)",
      region == 1 ~ "Central China (Central)",
      region == 2 ~ "Western China (West)",
      region == 3 ~ "Northeast China (Northeast)",
      TRUE ~ NA_character_
    )
  )

# 查看结果
cat("\n前10行结果：\n")
print(head(clean_data[c("NO", "province", "region", "region_label")], 10))

cat("\n区域分布（0=东部, 1=中部, 2=西部）：\n")
print(table(clean_data$region, useNA = "ifany"))

cat("\n各省份分布：\n")
print(table(clean_data$province, useNA = "ifany"))
# 加载必要的包
library(dplyr)
library(stringr)
# 查找慢性病列
chronic_col <- grep("慢性病", names(df), value = TRUE)[1]
cat("找到的慢性病列名：", chronic_col, "\n")

# 1. 预处理数据列（确保是字符型并去掉空格）
df$clean_col <- trimws(as.character(df[[chronic_col]]))

# 2. 计算种数
df <- df %>%
  mutate(
    disease_count_raw = case_when(
      # 如果是“无”或者是空值，计为 0
      is.na(clean_col) | clean_col == "" | clean_col == "无" ~ 0,
      
      # 核心逻辑：
      # str_remove_all 会把中文、数字、字母、括号、正斜杠全部删掉
      # 剩下的就是像 ⁝ 这样的分隔符。数一下剩下的长度，再 +1
      TRUE ~ {
        # 这里的正则匹配了所有汉字、字母、数字、斜杠和括号
        separators_only <- str_remove_all(clean_col, "[\\u4e00-\\u9fa5A-Za-z0-9/()（）]")
        nchar(separators_only) + 1
      }
    ),
    
    # 3. 分类编码
    disease_count = case_when(
      disease_count_raw == 0 ~ 0,
      disease_count_raw == 1 ~ 1,
      disease_count_raw >= 2 ~ 2,
      TRUE ~ 0
    )
  )

# --- 验证结果 ---
cat("查看前10行计算情况：\n")
print(head(df[, c("clean_col", "disease_count_raw", "disease_count")], 10))

# 检查是否有大于2的
cat("\n检查是否存在2种及以上的情况：\n")
print(table(df$disease_count_raw))

# 先查看被误删的"肌无力"相关条目
cat("\n--- 检查包含'肌无力'的条目 ---\n")
muscle_weakness <- df %>%
  filter(grepl("肌无力", .data[[chronic_col]]))
cat("包含'肌无力'的条目数：", nrow(muscle_weakness), "\n")
if(nrow(muscle_weakness) > 0) {
  print(head(muscle_weakness %>% select(原始序号, all_of(chronic_col)), 10))
}

# 修正版：正确识别"无"（表示无慢性病）而不是包含"无"字的疾病
# 问题条目应该是：同时包含"无"（作为独立含义）和其他疾病
# 而不是包含"无"字的疾病名称

# 方法：先找出所有疾病名称列表，排除那些疾病名称中包含"无"字的情况
# 常见的包含"无"字的疾病：肌无力、无脉症、无痛性心肌缺血等

# 定义真正的"无慢性病"标识（通常是独立的"无"或"无慢性病"）
no_disease_pattern <- "^(无|无慢性病)$"  # 精确匹配"无"或"无慢性病"

# 找出问题条目：不是精确的"无"，但包含"无"字，且不是疾病名称的一部分
# 更精确的方法：检查是否为"无"（独立）同时还有其他疾病

# 先分离出疾病列表，检查是否有明确的"无"
invalid_entries <- df %>%
  filter(
    !is.na(.data[[chronic_col]]),
    # 不是精确的"无"
    !grepl(no_disease_pattern, trimws(.data[[chronic_col]])),
    # 但包含"无"字
    grepl("无", .data[[chronic_col]])
  )

cat("\n--- 修正后的问题条目（可能是'无'和其他疾病混在一起）---\n")
cat("问题条目数量：", nrow(invalid_entries), "\n")

if(nrow(invalid_entries) > 0) {
  # 显示问题条目
  print(invalid_entries %>% 
          select(原始序号, 慢性病内容 = all_of(chronic_col)) %>% 
          head(20))
  
  # 询问是否删除
  cat("\n这些条目可能是'无'和其他疾病同时出现，是否删除？(y/n)\n")
  # 注意：如果是在脚本中运行，可以改为自动处理或手动检查
  answer <- "n"
  
  if(tolower(answer) == "y") {
    # 删除问题条目
    df <- df %>%
      filter(
        is.na(.data[[chronic_col]]) |
          grepl(no_disease_pattern, trimws(.data[[chronic_col]])) |
          (!grepl("无", .data[[chronic_col]]))
      )
    
    cat("已删除", nrow(invalid_entries), "个问题条目\n")
    cat("剩余行数：", nrow(df), "\n")
  } else {
    cat("保留所有条目\n")
  }
} else {
  cat("未发现明显的'无'和其他疾病混合的问题条目\n")
}
# 手动删除序号4779的条目，保留12074

cat("--- 手动删除前 ---\n")
cat("df原始行数：", nrow(df), "\n")

# 查看这两个条目的详细信息
cat("\n待处理的条目：\n")
target_entries <- df %>%
  filter(原始序号 %in% c("4779", "12074")) %>%
  select(原始序号, all_of(chronic_col), disease_count_raw, disease_count)
print(target_entries)

# 删除序号4779的条目
df <- df %>%
  filter(原始序号 != "4779")

cat("\n--- 手动删除后 ---\n")
cat("df剩余行数：", nrow(df), "\n")

# 验证12074是否被保留
cat("\n验证12074是否被保留：\n")
remaining <- df %>%
  filter(原始序号 == "12074") %>%
  select(原始序号, all_of(chronic_col), disease_count_raw, disease_count)

if(nrow(remaining) > 0) {
  cat("✓ 序号12074已被保留\n")
  print(remaining)
} else {
  cat("✗ 序号12074未被保留\n")
}

# 重新计算disease_count（确保12074的慢性病种数正确）
df <- df %>%
  mutate(
    clean_col = trimws(as.character(.data[[chronic_col]])),
    
    disease_count_raw = case_when(
      # 精确匹配"无"或"无慢性病"
      grepl("^(无|无慢性病)$", clean_col) ~ 0,
      is.na(clean_col) | clean_col == "" ~ 0,
      
      TRUE ~ {
        # 统计分隔符数量
        separators_only <- str_remove_all(clean_col, "[\\u4e00-\\u9fa5A-Za-z0-9/()（）]")
        nchar(separators_only) + 1
      }
    ),
    
    disease_count = case_when(
      disease_count_raw == 0 ~ 0,
      disease_count_raw == 1 ~ 1,
      disease_count_raw >= 2 ~ 2,
      TRUE ~ 0
    )
  )

# 查看12074重新计算后的结果
cat("\n--- 重新计算后的12074 ---\n")
updated <- df %>%
  filter(原始序号 == "12074") %>%
  select(原始序号, 慢性病内容 = all_of(chronic_col), disease_count_raw, disease_count)
print(updated)

# 查看最终分布
cat("\n--- 最终慢性病分布 ---\n")
cat("disease_count分布：\n")
print(table(df$disease_count, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (无慢性病):", sum(df$disease_count == 0, na.rm = TRUE), "\n")
cat("1 (1种慢性病):", sum(df$disease_count == 1, na.rm = TRUE), "\n")
cat("2 (2种及以上):", sum(df$disease_count == 2, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(df$disease_count)), "\n")

# 清理临时列
df <- df %>% select(-clean_col)

# 更新clean_data中的disease_count
cat("\n--- 更新clean_data中的disease_count ---\n")

# 确定序号列名
if("原始序号" %in% names(df)) {
  id_col_df <- "原始序号"
} else if("序号" %in% names(df)) {
  id_col_df <- "序号"
}

if("NO" %in% names(clean_data)) {
  id_col_clean <- "NO"
} else if("原始序号" %in% names(clean_data)) {
  id_col_clean <- "原始序号"
}

# 重新匹配到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(!!sym(id_col_df), disease_count),
    by = setNames(id_col_df, id_col_clean)
  )

# 查看更新后的clean_data
cat("\nclean_data中的disease_count分布：\n")
print(table(clean_data$disease_count, useNA = "ifany"))

cat("\n✓ 处理完成！\n")
# 重新计算慢性病种数（使用修正后的逻辑）
df <- df %>%
  mutate(
    clean_col = trimws(as.character(.data[[chronic_col]])),
    
    disease_count_raw = case_when(
      # 精确匹配"无"或"无慢性病"
      grepl(no_disease_pattern, clean_col) ~ 0,
      is.na(clean_col) | clean_col == "" ~ 0,
      
      TRUE ~ {
        # 统计分隔符数量
        separators_only <- str_remove_all(clean_col, "[\\u4e00-\\u9fa5A-Za-z0-9/()（）]")
        nchar(separators_only) + 1
      }
    ),
    
    disease_count = case_when(
      disease_count_raw == 0 ~ 0,
      disease_count_raw == 1 ~ 1,
      disease_count_raw >= 2 ~ 2,
      TRUE ~ 0
    )
  )

# 验证"肌无力"条目没有被误删
cat("\n--- 验证'肌无力'条目 ---\n")
muscle_check <- df %>%
  filter(grepl("肌无力", .data[[chronic_col]])) %>%
  select(原始序号, chronic_col, disease_count_raw, disease_count)

cat("包含'肌无力'的条目数：", nrow(muscle_check), "\n")
if(nrow(muscle_check) > 0) {
  print(head(muscle_check, 10))
}

# 查看最终分布
cat("\n--- 最终慢性病分布 ---\n")
cat("disease_count_raw 分布：\n")
print(table(df$disease_count_raw, useNA = "ifany"))

cat("\ndisease_count 分布（0=无, 1=1种, 2=2种及以上）：\n")
print(table(df$disease_count, useNA = "ifany"))

# 清理临时列
df <- df %>% select(-clean_col)

# 加载必要的包
library(dplyr)

# 确定序号列名
if("原始序号" %in% names(df)) {
  id_col_df <- "原始序号"
} else if("序号" %in% names(df)) {
  id_col_df <- "序号"
} else {
  id_col_df <- "NO"
}

if("NO" %in% names(clean_data)) {
  id_col_clean <- "NO"
} else if("原始序号" %in% names(clean_data)) {
  id_col_clean <- "原始序号"
} else if("序号" %in% names(clean_data)) {
  id_col_clean <- "序号"
}

cat("df使用的序号列：", id_col_df, "\n")
cat("clean_data使用的序号列：", id_col_clean, "\n")
cat("clean_data当前行数：", nrow(clean_data), "\n")
cat("clean_data当前列名：", paste(names(clean_data), collapse = ", "), "\n\n")

# 检查是否已存在disease_count列，如果存在则先删除
if("disease_count" %in% names(clean_data)) {
  cat("检测到已存在disease_count列，正在删除...\n")
  clean_data <- clean_data %>%
    select(-disease_count)
  cat("已删除旧的disease_count列\n\n")
}

# 准备要合并的数据
disease_data <- df %>%
  select(!!sym(id_col_df), disease_count) %>%
  distinct()  # 确保没有重复

cat("准备合并的数据：\n")
cat("disease_data行数：", nrow(disease_data), "\n")
cat("disease_data列名：", paste(names(disease_data), collapse = ", "), "\n")
cat("disease_count分布：\n")
print(table(disease_data$disease_count, useNA = "ifany"))

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(disease_data, by = setNames(id_col_df, id_col_clean))

# 查看合并结果
cat("\n--- 合并结果 ---\n")
cat("合并后clean_data行数：", nrow(clean_data), "\n")
cat("合并后clean_data列数：", ncol(clean_data), "\n")
cat("列名：", paste(names(clean_data), collapse = ", "), "\n\n")

# 查看disease_count的分布
cat("disease_count在clean_data中的分布：\n")
print(table(clean_data$disease_count, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (无慢性病):", sum(clean_data$disease_count == 0, na.rm = TRUE), "\n")
cat("1 (1种慢性病):", sum(clean_data$disease_count == 1, na.rm = TRUE), "\n")
cat("2 (2种及以上):", sum(clean_data$disease_count == 2, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$disease_count)), "\n")

# 查看前10行数据
cat("\nclean_data前10行：\n")
print(head(clean_data, 10))

# 检查匹配情况
cat("\n--- 匹配完整性检查 ---\n")
# 检查clean_data中是否有缺失值
na_count <- sum(is.na(clean_data$disease_count))
if(na_count > 0) {
  cat("有", na_count, "个disease_count缺失值\n")
  
  # 显示缺失值的NO
  missing_na <- clean_data %>%
    filter(is.na(disease_count)) %>%
    select(NO, everything()) %>%
    head(10)
  
  cat("缺失值示例（前10个）：\n")
  print(missing_na)
} else {
  cat("✓ 所有条目都已成功匹配disease_count\n")
}

cat("\n✓ 合并完成！\n")
# 查看disease_count分布
cat("\ndisease_count分布：\n")
print(table(clean_data$disease_count, useNA = "ifany"))

# 找出缺失值
missing_data <- clean_data %>%
  filter(is.na(disease_count))

na_count <- nrow(missing_data)

if(na_count > 0) {
  cat("\n有", na_count, "个disease_count缺失值\n")
  cat("缺失值的NO：", paste(missing_data$NO, collapse = ", "), "\n")
  print(missing_data)
  
  # 创建备注信息（使用na_count和缺失的NO）
  na_ids <- missing_data$NO
  
  remark_info <- data.frame(
    操作时间 = Sys.time(),
    删除条目数 = na_count,
    删除原因 = "慢性病数据问题：同时包含'无'和其他疾病，无法准确判断慢性病种数",
    删除序号 = paste(na_ids, collapse = ", "),
    备注 = "已从clean_data中删除上述条目"
  )
  
  # 删除缺失值条目
  clean_data <- clean_data %>%
    filter(!is.na(disease_count))
  
  cat("\n--- 删除操作 ---\n")
  cat("已删除", na_count, "个缺失值条目\n")
  cat("删除后clean_data行数：", nrow(clean_data), "\n")
  
  # 在clean_data中添加备注列
  clean_data <- clean_data %>%
    mutate(
      data_note = case_when(
        row_number() == 1 ~ paste("已删除", na_count, "个disease_count为NA的条目。",
                                  "删除原因：慢性病数据同时包含'无'和其他疾病。",
                                  "删除的序号：", paste(na_ids, collapse = ", ")),
        TRUE ~ NA_character_
      )
    )
  
  # 查看备注信息
  cat("\n--- 备注信息 ---\n")
  print(remark_info)
  cat("\n数据框备注：\n")
  cat(clean_data$data_note[1], "\n")
  
} else {
  cat("\n✓ 没有缺失值，数据完整\n")
}

# 查看最终结果
cat("\n--- 最终clean_data ---\n")
cat("最终行数：", nrow(clean_data), "\n")
cat("最终列名：", paste(names(clean_data), collapse = ", "), "\n")
cat("\ndisease_count最终分布：\n")
print(table(clean_data$disease_count, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (无慢性病):", sum(clean_data$disease_count == 0, na.rm = TRUE), "\n")
cat("1 (1种慢性病):", sum(clean_data$disease_count == 1, na.rm = TRUE), "\n")
cat("2 (2种及以上):", sum(clean_data$disease_count == 2, na.rm = TRUE), "\n")

# 加载必要的包
library(dplyr)

# 查找常住地列（近三个月您的常住地）
residence_col <- grep("常住地", names(df), value = TRUE)[1]
cat("找到的常住地列名：", residence_col, "\n")

# 查看原始数据分布
cat("\n原始数据分布：\n")
print(table(df[[residence_col]], useNA = "ifany"))

# 编码：农村=0, 城镇=1
df <- df %>%
  mutate(
    residence_code = case_when(
      .data[[residence_col]] == "农村" ~ 0,
      .data[[residence_col]] == "城镇" ~ 1,
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（0=农村, 1=城镇）：\n")
print(table(df$residence_code, useNA = "ifany"))

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, residence_code),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\nclean_data中常住地编码分布：\n")
print(table(clean_data$residence_code, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (农村):", sum(clean_data$residence_code == 0, na.rm = TRUE), "\n")
cat("1 (城镇):", sum(clean_data$residence_code == 1, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$residence_code)), "\n")

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "residence_code")], 10))

cat("\n✓ 常住地编码完成！\n")
# 加载必要的包
library(dplyr)

# 查找婚姻状况列
marital_col <- grep("婚姻", names(df), value = TRUE)[1]
cat("找到的婚姻状况列名：", marital_col, "\n")

# 查看原始数据分布
cat("\n原始婚姻状况分布：\n")
print(table(df[[marital_col]], useNA = "ifany"))

# 编码：0=未婚/离异/丧偶, 1=已婚
df <- df %>%
  mutate(
    marital_status = case_when(
      # 已婚相关
      .data[[marital_col]] %in% c("已婚（包括初婚有配偶、再婚有配偶、复婚有配偶）", 
                                  "已婚", 
                                  "初婚有配偶", 
                                  "再婚有配偶", 
                                  "复婚有配偶") ~ 1,
      # 未婚/离异/丧偶
      .data[[marital_col]] %in% c("未婚", "离异", "丧偶") ~ 0,
      # 其他情况
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（0=未婚/离异/丧偶, 1=已婚）：\n")
print(table(df$marital_status, useNA = "ifany"))

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, marital_status),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中婚姻状况分布 ---\n")
print(table(clean_data$marital_status, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (未婚/离异/丧偶 Unmarried):", sum(clean_data$marital_status == 0, na.rm = TRUE), "\n")
cat("1 (已婚 Married):", sum(clean_data$marital_status == 1, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$marital_status)), "\n")

# 添加标签列（可选）
clean_data <- clean_data %>%
  mutate(
    marital_label = case_when(
      marital_status == 0 ~ "Unmarried",
      marital_status == 1 ~ "Married",
      TRUE ~ NA_character_
    )
  )

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "marital_status", "marital_label")], 10))

cat("\n✓ 婚姻状况清洗完成！\n")

# 加载必要的包
library(dplyr)

# 查找子女数量列
children_col <- grep("子女数量", names(df), value = TRUE)[1]
cat("找到的子女数量列名：", children_col, "\n")

# 查看原始数据分布
cat("\n原始子女数量分布：\n")
print(table(df[[children_col]], useNA = "ifany"))

# 编码：0=无子女, 1=1个子女, 2=2个及以上子女
df <- df %>%
  mutate(
    number_of_children = case_when(
      # 无子女
      .data[[children_col]] == "0" ~ 0,
      # 1个子女
      .data[[children_col]] == "1" ~ 1,
      # 2个及以上子女
      .data[[children_col]] %in% c("2", "≥3", "2个", "3个", "3") ~ 2,
      # 处理文本格式
      grepl("≥3|3个及以上|3个以上", .data[[children_col]]) ~ 2,
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（0=无子女, 1=1个子女, 2=2个及以上）：\n")
print(table(df$number_of_children, useNA = "ifany"))

# 修复警告：使用 all_of() 选择列
cat("\n编码对照示例：\n")
sample_data <- df %>%
  select(原始序号, all_of(children_col), number_of_children) %>%
  filter(!is.na(.data[[children_col]])) %>%
  distinct() %>%
  head(20)
print(sample_data)

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, number_of_children),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中子女数量分布 ---\n")
print(table(clean_data$number_of_children, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (无子女 None):", sum(clean_data$number_of_children == 0, na.rm = TRUE), "\n")
cat("1 (1个子女 One child):", sum(clean_data$number_of_children == 1, na.rm = TRUE), "\n")
cat("2 (2个及以上 Two or more):", sum(clean_data$number_of_children == 2, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$number_of_children)), "\n")

# 添加标签列（可选）
clean_data <- clean_data %>%
  mutate(
    children_label = case_when(
      number_of_children == 0 ~ "None",
      number_of_children == 1 ~ "One child",
      number_of_children == 2 ~ "Two or more children",
      TRUE ~ NA_character_
    )
  )

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "number_of_children", "children_label")], 10))

cat("\n✓ 子女数量清洗完成！\n")

# ============================================
# 检查子女数量NA情况
cat("========== 子女数量NA检查 ==========\n\n")

# 1. 查看number_of_children的NA情况
cat("1. 子女数量缺失值统计：\n")
na_count <- sum(is.na(clean_data$number_of_children))
total_count <- nrow(clean_data)
na_percent <- round(na_count / total_count * 100, 2)

cat("总行数：", total_count, "\n")
cat("number_of_children为NA的数量：", na_count, "\n")
cat("NA比例：", na_percent, "%\n\n")

# 2. 查看number_of_children的分布
cat("2. 子女数量分布：\n")
print(table(clean_data$number_of_children, useNA = "ifany"))

# 3. 如果有NA，显示详细信息
if(na_count > 0) {
  cat("\n3. 存在NA值！详细信息如下：\n")
  
  # 显示NA的行的NO
  na_rows <- clean_data %>%
    filter(is.na(number_of_children)) %>%
    select(NO, number_of_children, everything())
  
  cat("NA条目数量：", nrow(na_rows), "\n")
  cat("NA条目的NO：", paste(head(na_rows$NO, 20), collapse = ", "), "\n")
  
  if(nrow(na_rows) > 20) {
    cat("... 还有", nrow(na_rows) - 20, "个\n")
  }
  
  cat("\nNA条目示例（前10行）：\n")
  print(head(na_rows, 10))
  
} else {
  cat("\n3. ✓ 没有NA值！子女数量数据完整。\n")
}

# 4. 检查其他相关列的NA情况
cat("\n4. 其他关键列NA情况：\n")
key_vars <- c("NO", "gender", "age", "disease_count", "marital_status", 
              "number_of_children" )

for(var in key_vars) {
  if(var %in% names(clean_data)) {
    na_var <- sum(is.na(clean_data[[var]]))
    if(na_var > 0) {
      cat("  - ", var, ": ", na_var, " 个NA\n", sep="")
    } else {
      cat("  - ", var, ": ✓ 无NA\n", sep="")
    }
  }
}

# 5. 总结
cat("\n5. 总结：\n")
if(na_count == 0) {
  cat("✅ 子女数量列没有NA值，数据清洗完成！\n")
} else {
  cat("⚠️ 子女数量列还有", na_count, "个NA值，需要进一步处理\n")
  cat("建议：删除这些NA行或进行填充\n")
}

cat("\n✓ 检查完成！\n")
# 如果还有NA，删除子女数量为NA的行
if(sum(is.na(clean_data$number_of_children)) > 0) {
  cat("正在删除子女数量为NA的行...\n")
  na_count_before <- sum(is.na(clean_data$number_of_children))
  
  clean_data <- clean_data %>%
    filter(!is.na(number_of_children))
  
  cat("已删除", na_count_before, "行\n")
  cat("删除后总行数：", nrow(clean_data), "\n")
} else {
  cat("✓ 子女数量列已经没有NA值\n")
}

# 加载必要的包
library(dplyr)

# 查找吸烟习惯列
smoking_col <- grep("吸烟", names(df), value = TRUE)[1]
cat("找到的吸烟习惯列名：", smoking_col, "\n")

# 查看原始数据分布
cat("\n原始吸烟习惯分布：\n")
print(table(df[[smoking_col]], useNA = "ifany"))

# 编码：0=不吸烟, 1=吸烟
df <- df %>%
  mutate(
    smoking_status = case_when(
      # 吸烟相关（当前吸烟）
      .data[[smoking_col]] %in% c("是，吸普通香烟", "是，吸电子烟", "是，两者都吸") ~ 1,
      # 不吸烟（包括从不吸烟和已戒烟）
      .data[[smoking_col]] %in% c("曾经有(已戒烟)", "否") ~ 0,
      # 处理可能的其他格式
      grepl("是", .data[[smoking_col]]) & !grepl("戒烟", .data[[smoking_col]]) ~ 1,
      grepl("否|戒烟", .data[[smoking_col]]) ~ 0,
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（0=不吸烟, 1=吸烟）：\n")
print(table(df$smoking_status, useNA = "ifany"))

# 查看编码对照示例
cat("\n编码对照示例：\n")
sample_data <- df %>%
  select(原始序号, all_of(smoking_col), smoking_status) %>%
  filter(!is.na(.data[[smoking_col]])) %>%
  distinct() %>%
  head(20)
print(sample_data)

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, smoking_status),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中吸烟习惯分布 ---\n")
print(table(clean_data$smoking_status, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (不吸烟 No):", sum(clean_data$smoking_status == 0, na.rm = TRUE), "\n")
cat("1 (吸烟 Yes):", sum(clean_data$smoking_status == 1, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$smoking_status)), "\n")

# 添加标签列（可选）
clean_data <- clean_data %>%
  mutate(
    smoking_label = case_when(
      smoking_status == 0 ~ "No",
      smoking_status == 1 ~ "Yes",
      TRUE ~ NA_character_
    )
  )

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "smoking_status", "smoking_label")], 10))

# 检查NA情况
cat("\n--- NA检查 ---\n")
na_count <- sum(is.na(clean_data$smoking_status))
if(na_count > 0) {
  cat("有", na_count, "个吸烟习惯缺失值\n")
  
  # 显示缺失值的NO
  missing_smoking <- clean_data %>%
    filter(is.na(smoking_status)) %>%
    select(NO, smoking_status)
  
  cat("缺失值的NO：", paste(head(missing_smoking$NO, 20), collapse = ", "), "\n")
} else {
  cat("✓ 没有缺失值\n")
}

cat("\n✓ 吸烟习惯清洗完成！\n")

# 加载必要的包
library(dplyr)

# 查找饮酒习惯列
alcohol_col <- grep("喝酒|饮酒", names(df), value = TRUE)[1]
cat("找到的饮酒习惯列名：", alcohol_col, "\n")

# 查看原始数据分布
cat("\n原始饮酒习惯分布：\n")
print(table(df[[alcohol_col]], useNA = "ifany"))

# 编码：0=不饮酒, 1=饮酒
df <- df %>%
  mutate(
    alcohol_intake = case_when(
      # 饮酒相关（当前饮酒）
      .data[[alcohol_col]] %in% c("一直喝", "过去不喝，现在喝") ~ 1,
      # 不饮酒（从不饮酒或已戒酒）
      .data[[alcohol_col]] %in% c("一直都不喝", "过去喝，现在不喝") ~ 0,
      # 处理可能的其他格式
      grepl("一直喝|现在喝", .data[[alcohol_col]]) & !grepl("不喝", .data[[alcohol_col]]) ~ 1,
      grepl("一直都不喝|现在不喝", .data[[alcohol_col]]) ~ 0,
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（0=不饮酒, 1=饮酒）：\n")
print(table(df$alcohol_intake, useNA = "ifany"))

# 查看编码对照示例
cat("\n编码对照示例：\n")
sample_data <- df %>%
  select(原始序号, all_of(alcohol_col), alcohol_intake) %>%
  filter(!is.na(.data[[alcohol_col]])) %>%
  distinct() %>%
  head(20)
print(sample_data)

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, alcohol_intake),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中饮酒习惯分布 ---\n")
print(table(clean_data$alcohol_intake, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("0 (不饮酒 No):", sum(clean_data$alcohol_intake == 0, na.rm = TRUE), "\n")
cat("1 (饮酒 Yes):", sum(clean_data$alcohol_intake == 1, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$alcohol_intake)), "\n")

# 添加标签列（可选）
clean_data <- clean_data %>%
  mutate(
    alcohol_label = case_when(
      alcohol_intake == 0 ~ "No",
      alcohol_intake == 1 ~ "Yes",
      TRUE ~ NA_character_
    )
  )

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "alcohol_intake", "alcohol_label")], 10))

# 检查NA情况
cat("\n--- NA检查 ---\n")
na_count <- sum(is.na(clean_data$alcohol_intake))
if(na_count > 0) {
  cat("有", na_count, "个饮酒习惯缺失值\n")
  
  # 显示缺失值的NO
  missing_alcohol <- clean_data %>%
    filter(is.na(alcohol_intake)) %>%
    select(NO, alcohol_intake)
  
  cat("缺失值的NO：", paste(head(missing_alcohol$NO, 20), collapse = ", "), "\n")
} else {
  cat("✓ 没有缺失值\n")
}

cat("\n✓ 饮酒习惯清洗完成！\n")
# 加载必要的包
library(dplyr)

# 查找家庭收入列
income_col <- grep("收入|月收入", names(df), value = TRUE)[1]
cat("找到的家庭收入列名：", income_col, "\n")

# 查看原始数据分布
cat("\n原始家庭收入分布：\n")
print(table(df[[income_col]], useNA = "ifany"))

# 编码：1=<3000, 2=3001-5000, 3=>5001
df <- df %>%
  mutate(
    household_income = case_when(
      # 收入 < 3000
      .data[[income_col]] %in% c("≤1000", "1001-2000", "2001-3000") ~ 1,
      # 收入 3001-5000
      .data[[income_col]] %in% c("3001-4000", "4001-5000") ~ 2,
      # 收入 > 5000
      .data[[income_col]] %in% c("5001-6000", "6001-9000", "9001-12000", "12001-15000", "≥15001") ~ 3,
      # 处理可能的其他格式
      grepl("≤1000|1001-2000|2001-3000", .data[[income_col]]) ~ 1,
      grepl("3001-4000|4001-5000", .data[[income_col]]) ~ 2,
      grepl("5001-6000|6001-9000|9001-12000|12001-15000|≥15001", .data[[income_col]]) ~ 3,
      TRUE ~ NA_real_
    )
  )

# 查看编码结果
cat("\n编码结果分布（1=<3000, 2=3001-5000, 3=>5001）：\n")
print(table(df$household_income, useNA = "ifany"))

# 查看编码对照示例
cat("\n编码对照示例：\n")
sample_data <- df %>%
  select(原始序号, all_of(income_col), household_income) %>%
  filter(!is.na(.data[[income_col]])) %>%
  distinct() %>%
  head(20)
print(sample_data)

# 合并到clean_data
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, household_income),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中家庭收入分布 ---\n")
print(table(clean_data$household_income, useNA = "ifany"))

cat("\n各分类样本数：\n")
cat("1 (< 3,000元):", sum(clean_data$household_income == 1, na.rm = TRUE), "\n")
cat("2 (3,001–5,000元):", sum(clean_data$household_income == 2, na.rm = TRUE), "\n")
cat("3 (> 5,001元):", sum(clean_data$household_income == 3, na.rm = TRUE), "\n")
cat("缺失:", sum(is.na(clean_data$household_income)), "\n")

# 添加标签列（可选）
clean_data <- clean_data %>%
  mutate(
    income_label = case_when(
      household_income == 1 ~ "≤3,000",
      household_income == 2 ~ "3,001–5,000",
      household_income == 3 ~ "≥5,001",
      TRUE ~ NA_character_
    )
  )

# 查看前10行
cat("\nclean_data前10行：\n")
print(head(clean_data[c("NO", "household_income", "income_label")], 10))

# 检查NA情况
cat("\n--- NA检查 ---\n")
na_count <- sum(is.na(clean_data$household_income))
if(na_count > 0) {
  cat("有", na_count, "个家庭收入缺失值\n")
  
  # 显示缺失值的NO
  missing_income <- clean_data %>%
    filter(is.na(household_income)) %>%
    select(NO, household_income)
  
  cat("缺失值的NO：", paste(head(missing_income$NO, 20), collapse = ", "), "\n")
} else {
  cat("✓ 没有缺失值\n")
}

cat("\n✓ 家庭收入清洗完成！\n")


###自我效能
# 加载必要的包
library(dplyr)

# ---------- 1. 定义三个条目的关键词 ----------
items_text <- c(
  "当面临困难的任务时，我确信我能够完成它们",
  "我将能够成功地克服许多挑战",
  "我有信心能有效地完成许多不同的任务"
)

# ---------- 2. 在df中查找这三个列 ----------
se_cols <- c()
for(item in items_text) {
  # 尝试精确匹配或包含关键词的列名
  found <- grep(item, names(df), value = TRUE, ignore.case = TRUE)
  if(length(found) == 0) {
    # 可能带有“125.”前缀
    found <- grep(paste0("125.*", item), names(df), value = TRUE, ignore.case = TRUE)
  }
  if(length(found) > 0) {
    se_cols <- c(se_cols, found[1])
  } else {
    stop(paste("未找到列:", item))
  }
}

cat("找到的自我效能感条目列名：\n")
for(i in 1:length(se_cols)) {
  cat(i, ":", se_cols[i], "\n")
}

# ---------- 3. 定义文本到数值的映射 ----------
map_scale <- c(
  "非常不同意" = 1,
  "不同意" = 2,
  "既不同意也不反对" = 3,
  "同意" = 4,
  "非常同意" = 5
)

# ---------- 4. 转换并计算总分 ----------
df <- df %>%
  mutate(
    se1 = map_scale[as.character(.data[[se_cols[1]]])],
    se2 = map_scale[as.character(.data[[se_cols[2]]])],
    se3 = map_scale[as.character(.data[[se_cols[3]]])]
  ) %>%
  # 如果任一题缺失，总分设为NA
  mutate(self_efficacy = rowSums(across(c(se1, se2, se3)), na.rm = FALSE))

# 查看转换后的分布
cat("\n--- 各条目数值分布 ---\n")
for(i in 1:3) {
  cat(se_cols[i], "\n")
  print(table(df[[paste0("se", i)]], useNA = "ifany"))
}

cat("\n--- 自我效能感总分分布 ---\n")
print(summary(df$self_efficacy))
cat("缺失值数量：", sum(is.na(df$self_efficacy)), "\n")

# ---------- 5. 将self_efficacy合并到clean_data ----------
# 如果clean_data中已有self_efficacy列，先删除
if("self_efficacy" %in% names(clean_data)) {
  cat("\n检测到clean_data中已存在self_efficacy列，正在删除...\n")
  clean_data <- clean_data %>% select(-self_efficacy)
}

# 合并（按原始序号）
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, self_efficacy),
    by = c("NO" = "原始序号")
  )

# ---------- 6. 查看clean_data中的结果 ----------
cat("\n--- clean_data中自我效能感总分分布 ---\n")
print(summary(clean_data$self_efficacy))

####大五人格
# 加载必要的包
library(dplyr)
library(stringr)

# ---------- 1. 定义10个题目的关键词 ----------
items_text <- c(
  "我认为我话不多",                     # 1
  "我认为我总体而言是信任他人的",        # 2
  "我认为我懒惰",                       # 3
  "我认为我抗压能力强，容易放松",        # 4
  "我认为我对艺术不怎么感兴趣",          # 5
  "我认为我开朗，社交能力强",            # 6
  "我认为我喜欢寻找别人的缺点",          # 7
  "我认为我工作细致周到",                # 8
  "我认为我容易紧张或者焦虑",            # 9
  "我认为我想象力丰富"                   # 10
)

# ---------- 2. 在df中查找这10个列 ----------
personality_cols <- c()
for(item in items_text) {
  # 尝试精确匹配或包含关键词的列名
  found <- grep(item, names(df), value = TRUE, ignore.case = TRUE)
  if(length(found) == 0) {
    # 可能带有“118.”前缀
    found <- grep(paste0("118.*", item), names(df), value = TRUE, ignore.case = TRUE)
  }
  if(length(found) > 0) {
    personality_cols <- c(personality_cols, found[1])
  } else {
    stop(paste("未找到列:", item))
  }
}

cat("找到的人格问卷列名：\n")
for(i in 1:length(personality_cols)) {
  cat(i, ":", personality_cols[i], "\n")
}

# ---------- 3. 定义文本到数值的映射（1-5分）----------
map_scale <- c(
  "非常不同意" = 1,
  "有点不同意" = 2,
  "既不同意也不反对" = 3,
  "有点同意" = 4,
  "非常同意" = 5
)

# ---------- 4. 将原始文本转换为数值 ----------
df <- df %>%
  mutate(
    p1 = map_scale[as.character(.data[[personality_cols[1]]])],
    p2 = map_scale[as.character(.data[[personality_cols[2]]])],
    p3 = map_scale[as.character(.data[[personality_cols[3]]])],
    p4 = map_scale[as.character(.data[[personality_cols[4]]])],
    p5 = map_scale[as.character(.data[[personality_cols[5]]])],
    p6 = map_scale[as.character(.data[[personality_cols[6]]])],
    p7 = map_scale[as.character(.data[[personality_cols[7]]])],
    p8 = map_scale[as.character(.data[[personality_cols[8]]])],
    p9 = map_scale[as.character(.data[[personality_cols[9]]])],
    p10 = map_scale[as.character(.data[[personality_cols[10]]])]
  )

# ---------- 5. 反向计分函数 ----------
reverse_score <- function(x) {
  6 - x
}

# ---------- 6. 计算各维度总分（反向题目已处理）----------
df <- df %>%
  mutate(
    # Extraversion (外向性): 1R + 6
    extraversion = reverse_score(p1) + p6,
    # Agreeableness (宜人性): 2 + 7R
    agreeableness = p2 + reverse_score(p7),
    # Conscientiousness (尽责性): 3R + 8
    conscientiousness = reverse_score(p3) + p8,
    # Neuroticism (神经质): 4R + 9
    neuroticism = reverse_score(p4) + p9,
    # Openness (开放性): 5R + 10
    openness = reverse_score(p5) + p10
  )

# ---------- 7. 查看各维度分布 ----------
cat("\n--- 人格维度得分分布 ---\n")
vars <- c("extraversion", "agreeableness", "conscientiousness", "neuroticism", "openness")
for(v in vars) {
  cat("\n", v, ":\n", sep="")
  print(summary(df[[v]]))
  cat("缺失值数量：", sum(is.na(df[[v]])), "\n")
}

# ---------- 8. 合并到clean_data ----------
cols_to_remove <- intersect(vars, names(clean_data))
if(length(cols_to_remove) > 0) {
  cat("\n检测到clean_data中已存在以下列，正在删除：", paste(cols_to_remove, collapse=", "), "\n")
  clean_data <- clean_data %>% select(-all_of(cols_to_remove))
}

# 合并
clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, all_of(vars)),
    by = c("NO" = "原始序号")
  )
###自评家庭社会地位
# 加载必要的包
library(dplyr)

# 查找家庭社会地位列
status_col <- grep("社会地位|地位", names(df), value = TRUE)[1]
cat("找到的家庭社会地位列名：", status_col, "\n")

# 查看原始数据分布
cat("\n原始数据分布：\n")
print(table(df[[status_col]], useNA = "ifany"))

# 转换为数值型（1-7）
df <- df %>%
  mutate(
    family_social_status = as.numeric(as.character(.data[[status_col]]))
  )

# 检查转换后的分布
cat("\n转换后分布：\n")
print(table(df$family_social_status, useNA = "ifany"))
cat("缺失值数量：", sum(is.na(df$family_social_status)), "\n")

# 可选：检查是否有超出1-7的值
invalid_values <- df %>% 
  filter(!is.na(family_social_status) & (family_social_status < 1 | family_social_status > 7)) %>%
  select(原始序号, status_col, family_social_status)

if(nrow(invalid_values) > 0) {
  cat("\n注意：发现超出1-7范围的值，将设为NA：\n")
  print(invalid_values)
  df <- df %>%
    mutate(family_social_status = ifelse(family_social_status >= 1 & family_social_status <= 7, 
                                         family_social_status, NA))
}

# 合并到clean_data（如果已存在则先删除）
if("family_social_status" %in% names(clean_data)) {
  cat("\n检测到clean_data中已存在family_social_status列，正在删除...\n")
  clean_data <- clean_data %>% select(-family_social_status)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, family_social_status),
    by = c("NO" = "原始序号")
  )

# 查看clean_data中的结果
cat("\n--- clean_data中家庭社会地位分布 ---\n")
print(summary(clean_data$family_social_status))

cat("\n各分数样本数：\n")
for(i in 1:7) {
  cat(i, "分：", sum(clean_data$family_social_status == i, na.rm = TRUE), "\n")
}
cat("缺失：", sum(is.na(clean_data$family_social_status)), "\n")


# 确保加载必要的包
library(dplyr)
library(stringr)
####sleep
# ==========================================
# 1. 自动定位列名 (基于您的问卷编号)
# ==========================================
col_bed     <- grep("176.*上床睡觉", names(df), value = TRUE)[1]
col_rise    <- grep("177.*起床", names(df), value = TRUE)[1]
col_latency <- grep("178.*入睡", names(df), value = TRUE)[1]
col_duration<- grep("179.*睡眠.*小时", names(df), value = TRUE)[1]
col_disturb <- grep("180.*半夜|清晨醒来", names(df), value = TRUE)[1]
col_quality <- grep("181.*睡眠质量", names(df), value = TRUE)[1]

# ==========================================
# 2. 核心计算流程 (已修复NA匹配和时间逻辑)
# ==========================================
df <- df %>%
  mutate(
    # --- 维度 1：主观睡眠质量 (Q181) ---
    s1 = case_when(
      str_trim(as.character(.data[[col_quality]])) == "很好" ~ 0,
      str_trim(as.character(.data[[col_quality]])) == "较好" ~ 1,
      str_trim(as.character(.data[[col_quality]])) == "较差" ~ 2,
      str_trim(as.character(.data[[col_quality]])) == "很差" ~ 3,
      TRUE ~ NA_real_
    ),
    
    # --- 维度 2：入睡时间 (Q178) ---
    s2 = case_when(
      str_squish(as.character(.data[[col_latency]])) == "≤15分钟" ~ 0,
      str_squish(as.character(.data[[col_latency]])) == "16-30分钟" ~ 1,
      str_squish(as.character(.data[[col_latency]])) == "31-60分钟" ~ 2,
      str_squish(as.character(.data[[col_latency]])) == "＞60分钟" ~ 3,
      TRUE ~ NA_real_
    ),
    
    # --- 维度 3：睡眠时长 (Q179) ---
    s3 = case_when(
      str_squish(as.character(.data[[col_duration]])) == "＞7小时" ~ 0,
      str_squish(as.character(.data[[col_duration]])) == "6-7小时" ~ 1,
      str_squish(as.character(.data[[col_duration]])) == "5-6小时" ~ 2,
      str_squish(as.character(.data[[col_duration]])) == "＜5小时" ~ 3,
      TRUE ~ NA_real_
    ),
    
    # --- 维度 4：夜间觉醒 (Q180) ---
    s4 = case_when(
      str_squish(as.character(.data[[col_disturb]])) == "无" ~ 0,
      str_detect(
        str_squish(as.character(.data[[col_disturb]])),
        "^(&lt;|<|＜|≤)?\\s*1次"
      ) ~ 1,
      str_detect(str_squish(as.character(.data[[col_disturb]])), "^1-2次") ~ 2,
      str_detect(str_squish(as.character(.data[[col_disturb]])), "^[≥＞>]?\\s*3次") ~ 3,
      TRUE ~ NA_real_
    ),
    
    # --- 维度 5：睡眠效率 (24小时制标准化版) ---
    # 上床时间1–4点视为凌晨；5–11点视为晚上并加12小时；
    # 12和24点视为午夜；起床时间24转为0。
    tmp_bed_raw = str_squish(as.character(.data[[col_bed]])),
    tmp_rise_raw = str_squish(as.character(.data[[col_rise]])),
    bed_hour = suppressWarnings(as.numeric(str_extract(tmp_bed_raw, "^[0-9]+"))),
    rise_hour = suppressWarnings(as.numeric(str_extract(tmp_rise_raw, "^[0-9]+"))),
    bed_hour = case_when(
      bed_hour == 12 | bed_hour == 24 ~ 0,
      bed_hour >= 5 & bed_hour <= 11 ~ bed_hour + 12,
      TRUE ~ bed_hour
    ),
    rise_hour = if_else(rise_hour == 24, 0, rise_hour),
    tmp_bed = sprintf("%02d:00", as.integer(bed_hour)),
    tmp_rise = sprintf("%02d:00", as.integer(rise_hour)),
    
    # B. 转换为固定日期 2022-10-01 的时间对象
    t_bed  = as.POSIXct(paste("2022-10-01", tmp_bed), format="%Y-%m-%d %H:%M"),
    t_rise = as.POSIXct(paste("2022-10-01", tmp_rise), format="%Y-%m-%d %H:%M"),
    
    # C. 跨零点修正：如果起床 <= 上床，起床时间加 1 天
    t_rise = if_else(t_rise <= t_bed, t_rise + days(1), t_rise),
    
    # D. 计算卧床时长
    h_in_bed = as.numeric(difftime(t_rise, t_bed, units="hours")),
    
    # E. 睡眠小时数取中值（用于计算效率）
    h_actual = case_when(
      s3 == 0 ~ 7.5,
      s3 == 1 ~ 6.5,
      s3 == 2 ~ 5.5,
      s3 == 3 ~ 4.5,
      TRUE ~ NA_real_
    ),
    
    # F. 计算效率；卧床时间不合理或效率>100%时设为缺失
    eff_pct_raw = (h_actual / h_in_bed) * 100,
    eff_valid = !is.na(h_in_bed) & h_in_bed >= 3 & h_in_bed <= 16 &
      !is.na(eff_pct_raw) & eff_pct_raw <= 100,
    sleep_efficiency_percent = if_else(eff_valid, eff_pct_raw, NA_real_),
    s5 = case_when(
      !eff_valid ~ NA_real_,
      sleep_efficiency_percent > 85 ~ 0,
      sleep_efficiency_percent >= 75 ~ 1,
      sleep_efficiency_percent >= 65 ~ 2,
      sleep_efficiency_percent < 65 ~ 3,
      TRUE ~ NA_real_
    ),
    
    # --- 3. 最终汇总得分 ---
    bpsqi_total = s1 + s2 + s3 + s4 + s5,
    poor_sleep_status = if_else(bpsqi_total > 5, 1, 0)
  ) %>%
  # --- 4. 彻底删除所有中间变量列 ---
  select(
    -tmp_bed_raw, -tmp_rise_raw, -bed_hour, -rise_hour,
    -tmp_bed, -tmp_rise, -t_bed, -t_rise, -h_actual, -eff_pct_raw, -eff_valid
  )

# ==========================================
# 3. 结果验证报告 (诊断NA来源)
# ==========================================
cat("\n--- B-PSQI 计分自检报告 ---\n")
cat("总样本量：", nrow(df), "\n")
cat("计算成功的样本：", sum(!is.na(df$bpsqi_total)), "\n")
cat("缺失值(NA)数量：", sum(is.na(df$bpsqi_total)), "\n")

if(sum(is.na(df$bpsqi_total)) > 0){
  cat("\n警告：存在缺失值！可能是因为受访者有漏填题目。\n")
  cat("缺失样本详情：\n")
  print(df[is.na(df$bpsqi_total), c(col_bed, col_rise, col_duration, "h_in_bed", "bpsqi_total")])
}

cat("\n--- 睡眠状态分布 (0=好, 1=差) ---\n")
print(table(df$poor_sleep_status, useNA = "ifany"))

# 合并睡眠质量结果到 clean_data
# 如果 clean_data 中已存在这些列，先删除
if("bpsqi_total" %in% names(clean_data)) clean_data <- clean_data %>% select(-bpsqi_total)
if("poor_sleep_status" %in% names(clean_data)) clean_data <- clean_data %>% select(-poor_sleep_status)

# 按原始序号合并（假设 df 中有“原始序号”列，clean_data 中有“NO”列）
clean_data <- clean_data %>%
  left_join(
    df %>% transmute(
      原始序号,
      bpsqi_s1_quality = s1,
      bpsqi_s2_latency = s2,
      bpsqi_s3_duration = s3,
      bpsqi_s4_disturbance = s4,
      bpsqi_s5_efficiency = s5,
      hours_in_bed = h_in_bed,
      sleep_efficiency_percent = sleep_efficiency_percent,
      bpsqi_total,
      poor_sleep_status
    ),
    by = c("NO" = "原始序号")
  )

# 检查合并结果
cat("合并完成。clean_data 新增列：bpsqi_total, poor_sleep_status\n")
cat("bpsqi_total 缺失值数量：", sum(is.na(clean_data$bpsqi_total)), "\n")
cat("poor_sleep_status 分布：\n")
print(table(clean_data$poor_sleep_status, useNA = "ifany"))
# 重命名 bpsqi_total 为 sleep_quality
clean_data <- clean_data %>%
  rename(sleep_quality = bpsqi_total)

# 验证重命名结果
cat("重命名后 clean_data 列名：\n")
print(names(clean_data))

cat("\nsleep_quality 缺失值数量：", sum(is.na(clean_data$sleep_quality)), "\n")


####孤独感
# 加载必要的包
library(dplyr)
library(stringr)

# 1. 定位三个孤独感条目列
loneliness_items <- c(
  "您感到被遗忘",
  "您感到与他人隔绝",
  "您觉得自己缺乏陪伴"
)

loneliness_cols <- c()
for(item in loneliness_items) {
  col <- grep(paste0("122.*", item), names(df), value = TRUE)
  if(length(col) == 0) col <- grep(item, names(df), value = TRUE)
  if(length(col) == 0) stop(paste("未找到列:", item))
  loneliness_cols <- c(loneliness_cols, col[1])
}

cat("找到的孤独感条目列名：\n")
for(i in 1:3) cat(i, ":", loneliness_cols[i], "\n")

# 2. 编码并计算总分
df <- df %>%
  mutate(
    loneliness1 = case_when(
      .data[[loneliness_cols[1]]] == "几乎从不" ~ 1,
      .data[[loneliness_cols[1]]] == "有时" ~ 2,
      .data[[loneliness_cols[1]]] == "经常" ~ 3,
      TRUE ~ NA_real_
    ),
    loneliness2 = case_when(
      .data[[loneliness_cols[2]]] == "几乎从不" ~ 1,
      .data[[loneliness_cols[2]]] == "有时" ~ 2,
      .data[[loneliness_cols[2]]] == "经常" ~ 3,
      TRUE ~ NA_real_
    ),
    loneliness3 = case_when(
      .data[[loneliness_cols[3]]] == "几乎从不" ~ 1,
      .data[[loneliness_cols[3]]] == "有时" ~ 2,
      .data[[loneliness_cols[3]]] == "经常" ~ 3,
      TRUE ~ NA_real_
    ),
    loneliness_score = rowSums(across(c(loneliness1, loneliness2, loneliness3)), na.rm = FALSE)
  )

# 3. 合并到 clean_data
if("loneliness_score" %in% names(clean_data)) {
  clean_data <- clean_data %>% select(-loneliness_score)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, loneliness_score),
    by = c("NO" = "原始序号")
  )

# 4. 检查结果
cat("\n--- 孤独感得分分布 ---\n")
summary(clean_data$loneliness_score)
cat("缺失值数量：", sum(is.na(clean_data$loneliness_score)), "\n")

###EQ-5D-5L
# 加载必要的包
library(dplyr)
library(stringr)

# ==========================================
# 1. 定位 EQ-5D-5L 五个维度的列（根据您的问卷编号和文本）
# ==========================================
col_mo <- grep("189.*行动能力", names(df), value = TRUE)[1]
col_sc <- grep("190.*自我照顾", names(df), value = TRUE)[1]
col_ua <- grep("191.*日常活动", names(df), value = TRUE)[1]
col_pd <- grep("192.*疼痛", names(df), value = TRUE)[1]
col_ad <- grep("193.*焦虑", names(df), value = TRUE)[1]

cat("找到的 EQ-5D-5L 列名：\n")
cat("行动能力：", col_mo, "\n")
cat("自我照顾：", col_sc, "\n")
cat("日常活动：", col_ua, "\n")
cat("疼痛/不适：", col_pd, "\n")
cat("焦虑/抑郁：", col_ad, "\n\n")

# ==========================================
# 2. 提取五个维度的水平（1-5），并计算健康效用值
# ==========================================
df <- df %>%
  mutate(
    # --- 维度水平提取（基于中文描述）---
    mo_level = case_when(
      str_detect(.data[[col_mo]], "没有") ~ 1,
      str_detect(.data[[col_mo]], "一点") ~ 2,
      str_detect(.data[[col_mo]], "中度") ~ 3,
      str_detect(.data[[col_mo]], "严重") ~ 4,
      str_detect(.data[[col_mo]], "非常|无法") ~ 5,
      TRUE ~ NA_real_
    ),
    sc_level = case_when(
      str_detect(.data[[col_sc]], "没有") ~ 1,
      str_detect(.data[[col_sc]], "一点") ~ 2,
      str_detect(.data[[col_sc]], "中度") ~ 3,
      str_detect(.data[[col_sc]], "严重") ~ 4,
      str_detect(.data[[col_sc]], "非常|无法") ~ 5,
      TRUE ~ NA_real_
    ),
    ua_level = case_when(
      str_detect(.data[[col_ua]], "没有") ~ 1,
      str_detect(.data[[col_ua]], "一点") ~ 2,
      str_detect(.data[[col_ua]], "中度") ~ 3,
      str_detect(.data[[col_ua]], "严重") ~ 4,
      str_detect(.data[[col_ua]], "非常|无法") ~ 5,
      TRUE ~ NA_real_
    ),
    pd_level = case_when(
      str_detect(.data[[col_pd]], "没有") ~ 1,
      str_detect(.data[[col_pd]], "一点") ~ 2,
      str_detect(.data[[col_pd]], "中度") ~ 3,
      str_detect(.data[[col_pd]], "严重") ~ 4,
      str_detect(.data[[col_pd]], "非常|无法") ~ 5,
      TRUE ~ NA_real_
    ),
    ad_level = case_when(
      str_detect(.data[[col_ad]], "没有") ~ 1,
      str_detect(.data[[col_ad]], "一点") ~ 2,
      str_detect(.data[[col_ad]], "中度") ~ 3,
      str_detect(.data[[col_ad]], "严重") ~ 4,
      str_detect(.data[[col_ad]], "非常|无法") ~ 5,
      TRUE ~ NA_real_
    ),
    
    # --- 生成健康状态画像（如 "11211"）---
    eq5d_profile = paste0(mo_level, sc_level, ua_level, pd_level, ad_level),
    eq5d_profile = if_else(str_detect(eq5d_profile, "NA"), NA_character_, eq5d_profile),
    
    # --- 中国 EQ-5D-5L 价值集权重（MULT8r Rescaled）---
    mo_dis = case_when(mo_level == 1 ~ 0, mo_level == 2 ~ 0.066, mo_level == 3 ~ 0.158, 
                       mo_level == 4 ~ 0.287, mo_level == 5 ~ 0.345, TRUE ~ 0),
    sc_dis = case_when(sc_level == 1 ~ 0, sc_level == 2 ~ 0.048, sc_level == 3 ~ 0.116, 
                       sc_level == 4 ~ 0.210, sc_level == 5 ~ 0.253, TRUE ~ 0),
    ua_dis = case_when(ua_level == 1 ~ 0, ua_level == 2 ~ 0.045, ua_level == 3 ~ 0.107, 
                       ua_level == 4 ~ 0.194, ua_level == 5 ~ 0.233, TRUE ~ 0),
    pd_dis = case_when(pd_level == 1 ~ 0, pd_level == 2 ~ 0.058, pd_level == 3 ~ 0.138, 
                       pd_level == 4 ~ 0.252, pd_level == 5 ~ 0.302, TRUE ~ 0),
    ad_dis = case_when(ad_level == 1 ~ 0, ad_level == 2 ~ 0.049, ad_level == 3 ~ 0.118, 
                       ad_level == 4 ~ 0.215, ad_level == 5 ~ 0.258, TRUE ~ 0),
    
    # --- 计算健康效用值 ---
    eq5d_utility = if_else(
      is.na(eq5d_profile), 
      NA_real_, 
      1 - (mo_dis + sc_dis + ua_dis + pd_dis + ad_dis)
    )
  ) %>%
  # --- 删除所有中间变量，保持 df 整洁 ---
  select(-mo_level, -sc_level, -ua_level, -pd_level, -ad_level,
         -mo_dis, -sc_dis, -ua_dis, -pd_dis, -ad_dis,
         -eq5d_profile)

# ==========================================
# 3. 合并到 clean_data
# ==========================================
# 如果 clean_data 中已存在 eq5d_utility，先删除
if("eq5d_utility" %in% names(clean_data)) {
  cat("检测到 clean_data 中已有 eq5d_utility 列，正在删除...\n")
  clean_data <- clean_data %>% select(-eq5d_utility)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, eq5d_utility),
    by = c("NO" = "原始序号")
  )

# ==========================================
# 4. 验证结果
# ==========================================
cat("\n--- EQ-5D-5L 健康效用值计算完成 ---\n")
cat("clean_data 中效用值缺失数量：", sum(is.na(clean_data$eq5d_utility)), "\n")
cat("效用值范围：", 
    round(min(clean_data$eq5d_utility, na.rm = TRUE), 3), 
    "~", 
    round(max(clean_data$eq5d_utility, na.rm = TRUE), 3), "\n")
cat("有效样本数：", sum(!is.na(clean_data$eq5d_utility)), "\n")
# 将 eq5d_utility 重命名为 quality_of_life
clean_data <- clean_data %>%
  rename(quality_of_life = eq5d_utility)

# 验证重命名结果
cat("重命名后 clean_data 中的列名：\n")
print(names(clean_data))
cat("\nquality_of_life 缺失值数量：", sum(is.na(clean_data$quality_of_life)), "\n")
###社会支持
# 加载必要的包
library(dplyr)
library(stringr)

# ==========================================
# 1. 定位三个社会支持条目列（基于问卷文本）
# ==========================================
support_items <- c(
  "在需要时我能够从家庭获得感情上的帮助和支持",
  "我的朋友们能真正的帮助我",
  "在我的生活中有某些人（领导、亲戚、同事）关心着我的感情"
)

support_cols <- c()
for(item in support_items) {
  # 先尝试包含题号“124”的列名
  col <- grep(paste0("124.*", item), names(df), value = TRUE)
  if(length(col) == 0) {
    # 否则直接匹配文本
    col <- grep(item, names(df), value = TRUE)
  }
  if(length(col) == 0) {
    stop(paste("未找到社会支持条目列:", item))
  }
  support_cols <- c(support_cols, col[1])
}

cat("找到的社会支持条目列名：\n")
for(i in 1:3) cat(i, ":", support_cols[i], "\n")

# ==========================================
# 2. 选项到数值的映射
# ==========================================
map_support <- c(
  "极不同意" = 1,
  "很不同意" = 2,
  "稍不同意" = 3,
  "中立" = 4,
  "稍同意" = 5,
  "很同意" = 6,
  "极同意" = 7
)

# ==========================================
# 3. 编码并计算总分
# ==========================================
df <- df %>%
  mutate(
    support1 = map_support[as.character(.data[[support_cols[1]]])],
    support2 = map_support[as.character(.data[[support_cols[2]]])],
    support3 = map_support[as.character(.data[[support_cols[3]]])],
    perceived_social_support = rowSums(across(c(support1, support2, support3)), na.rm = FALSE)
  ) %>%
  # 删除临时列
  select(-support1, -support2, -support3)

# 查看结果
cat("\n--- 感知社会支持得分分布 ---\n")
summary(df$perceived_social_support)
cat("缺失值数量：", sum(is.na(df$perceived_social_support)), "\n")

# ==========================================
# 4. 合并到 clean_data
# ==========================================
if("perceived_social_support" %in% names(clean_data)) {
  cat("\n检测到 clean_data 中已有 perceived_social_support 列，正在删除...\n")
  clean_data <- clean_data %>% select(-perceived_social_support)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, perceived_social_support),
    by = c("NO" = "原始序号")
  )

cat("\n--- 合并后 clean_data 中感知社会支持情况 ---\n")
cat("缺失值数量：", sum(is.na(clean_data$perceived_social_support)), "\n")
cat("有效样本数：", sum(!is.na(clean_data$perceived_social_support)), "\n")
###family health

# 加载必要的包
library(dplyr)
library(stringr)

# ==========================================
# 1. 提取10个题目的完整列名
# ==========================================
# 使用核心关键词确保 100% 匹配到列
keywords <- c(
  "互相支持", 
  "感到有安全感", 
  "寻求医疗服务", 
  "做出改变", 
  "保持希望", 
  "不信任医护人员", 
  "向家人以外的人寻求帮助", 
  "借到钱", 
  "没有闲钱", 
  "住房不能满足"
)

# 自动在 df 中搜索匹配的列名
fh_cols <- sapply(keywords, function(k) grep(k, names(df), value = TRUE)[1])
names(fh_cols) <- NULL # 清除命名，保持干净的字符向量

cat("--- 成功定位的列名 ---\n")
print(fh_cols)

# ==========================================
# 2. 定义【去空格+赋分】的专用函数
# ==========================================
score_fh_item <- function(x) {
  # 彻底清除字符串中的所有空格、换行符、制表符
  clean_txt <- str_replace_all(as.character(x), "[\\s\\n\\r\\t]", "")
  
  # 映射分数 (基于清洗后干净的文本)
  case_when(
    str_detect(clean_txt, "非常不同意") ~ 1,
    str_detect(clean_txt, "有些不同意") ~ 2,
    str_detect(clean_txt, "既不同意也不反对") ~ 3,
    str_detect(clean_txt, "有些同意")   ~ 4,
    str_detect(clean_txt, "非常同意")   ~ 5,
    TRUE ~ NA_real_
  )
}

# ==========================================
# 3. 计算各题得分与总分 (自动处理反向题)
# ==========================================
df <- df %>%
  mutate(
    # 正常计分项
    fh1 = score_fh_item(.data[[fh_cols[1]]]),
    fh2 = score_fh_item(.data[[fh_cols[2]]]),
    fh3 = score_fh_item(.data[[fh_cols[3]]]),
    fh4 = score_fh_item(.data[[fh_cols[4]]]),
    fh5 = score_fh_item(.data[[fh_cols[5]]]),
    fh7 = score_fh_item(.data[[fh_cols[7]]]),
    fh8 = score_fh_item(.data[[fh_cols[8]]]),
    
    # 反向计分项 (第6, 9, 10题: 用 6 减去原得分)
    fh6  = 6 - score_fh_item(.data[[fh_cols[6]]]),
    fh9  = 6 - score_fh_item(.data[[fh_cols[9]]]),
    fh10 = 6 - score_fh_item(.data[[fh_cols[10]]])
  ) %>%
  mutate(
    # 计算总分 (如果有任何一题是NA，相加结果也会是NA)
    family_health_score = fh1 + fh2 + fh3 + fh4 + fh5 + fh6 + fh7 + fh8 + fh9 + fh10
  ) %>%
  # 计算完毕，删除这些临时列，保持 df 干净
  select(-fh1, -fh2, -fh3, -fh4, -fh5, -fh6, -fh7, -fh8, -fh9, -fh10)

# ==========================================
# 4. 合并结果到 clean_data
# ==========================================
# 如果 clean_data 中已经存在以前算错的列，先删除，防止合并产生 .x .y
if("family_health_score" %in% names(clean_data)) {
  clean_data <- clean_data %>% select(-family_health_score)
}

# 匹配序号进行合并
idx_col <- grep("序号", names(df), value = TRUE)[1] 
clean_data <- clean_data %>% 
  left_join(
    df %>% select(all_of(idx_col), family_health_score), 
    by = c("NO" = idx_col)
  ) 

# ==========================================
# 5. 打印最终检验报告
# ==========================================
cat("\n--- 家庭健康总分计算报告 ---\n") 
cat("总样本量：", nrow(clean_data), "\n") 
cat("成功计算得分人数：", sum(!is.na(clean_data$family_health_score)), "\n") 
cat("存在真实漏填的 NA 人数：", sum(is.na(clean_data$family_health_score)), "\n")
cat("总分范围：", 
    min(clean_data$family_health_score, na.rm = TRUE), "~", 
    max(clean_data$family_health_score, na.rm = TRUE), "\n")
# 加载必要的包
#邻里关系
library(dplyr)
library(stringr)
# ==========================================
# 1. 定位邻居关系列（问题75）
# ==========================================
col_neighbour <- grep("75.*家人和邻居间的关系", names(df), value = TRUE)[1]
if(is.na(col_neighbour)) col_neighbour <- grep("邻居", names(df), value = TRUE)[1]  # 备选
if(is.na(col_neighbour)) stop("未找到邻居关系列，请手动指定列名")
cat("找到的邻居关系列名：", col_neighbour, "\n")
# ==========================================
# 2. 转换为数值（1-7）
# ==========================================
df <- df %>%
  mutate(
    neighbourhood_relationships_raw = as.character(.data[[col_neighbour]]),
    # 提取数字（支持"5"、"5分"等格式）
    neighbourhood_relationships = as.numeric(str_extract(neighbourhood_relationships_raw, "[0-9]+"))
  ) %>%
  # 限制在1-7范围，超出设为NA
  mutate(
    neighbourhood_relationships = ifelse(neighbourhood_relationships >= 1 & neighbourhood_relationships <= 7,
                                         neighbourhood_relationships, NA_real_)
  ) %>%
  select(-neighbourhood_relationships_raw)  # 删除临时列

# 查看结果
cat("\n--- 邻居关系得分分布 ---\n")
print(table(df$neighbourhood_relationships, useNA = "ifany"))
cat("缺失值数量：", sum(is.na(df$neighbourhood_relationships)), "\n")

# ==========================================
# 3. 合并到 clean_data
# ==========================================
if("neighbourhood_relationships" %in% names(clean_data)) {
  cat("\n检测到 clean_data 中已有 neighbourhood_relationships 列，正在删除...\n")
  clean_data <- clean_data %>% select(-neighbourhood_relationships)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, neighbourhood_relationships),
    by = c("NO" = "原始序号")
  )

cat("\n--- clean_data 中邻居关系情况 ---\n")
print(table(clean_data$neighbourhood_relationships, useNA = "ifany"))
cat("缺失值数量：", sum(is.na(clean_data$neighbourhood_relationships)), "\n")

cat("\n✓ 邻居关系清洗完成！\n")
###well-being
# 加载必要的包
library(dplyr)
library(stringr)

# ==========================================
# 1. 定义5个WHO-5条目的关键词（用于匹配列名）
# ==========================================
who5_items <- c(
  "我感到快乐，心情舒畅",
  "我感觉宁静和放松",
  "我感觉充满活力，精力充沛",
  "我睡醒的时候感到清新，得到足够的休息",
  "我每天生活充满了有趣的事情"
)

# ==========================================
# 2. 在df中自动定位这5个列
# ==========================================
who5_cols <- c()
for(item in who5_items) {
  # 先尝试匹配带有“123.”前缀的列名
  col <- grep(paste0("123.*", item), names(df), value = TRUE)
  if(length(col) == 0) {
    # 如果没有，尝试直接匹配文本
    col <- grep(item, names(df), value = TRUE)
  }
  if(length(col) == 0) {
    stop(paste("未找到WHO-5条目列:", item))
  }
  who5_cols <- c(who5_cols, col[1])
}

cat("找到的WHO-5条目列名：\n")
for(i in 1:5) cat(i, ":", who5_cols[i], "\n")

# ==========================================
# 3. 定义选项到数值的映射（0-5分）
# ==========================================
map_who5 <- c(
  "从未有过" = 0,
  "有时候" = 1,
  "少于一般的时间" = 2,
  "超过一半的时间" = 3,
  "大部分时间" = 4,
  "所有时间" = 5
)

# ==========================================
# 4. 提取原始分数并建立临时变量
# ==========================================
df <- df %>%
  mutate(
    who1 = map_who5[as.character(.data[[who5_cols[1]]])],
    who2 = map_who5[as.character(.data[[who5_cols[2]]])],
    who3 = map_who5[as.character(.data[[who5_cols[3]]])],
    who4 = map_who5[as.character(.data[[who5_cols[4]]])],
    who5 = map_who5[as.character(.data[[who5_cols[5]]])]
  )

# ==========================================
# 5. 计算WHO-5总分（0-25），任一题缺失则总分缺失
# ==========================================
df <- df %>%
  mutate(
    who5_total = rowSums(across(c(who1, who2, who3, who4, who5)), na.rm = FALSE),
    # 低幸福感：总分<13
    low_wellbeing = ifelse(who5_total < 13, 1, 0)
  ) %>%
  select(-who1, -who2, -who3, -who4, -who5)  # 删除临时列

# 查看结果
cat("\n--- WHO-5 幸福感总分分布 ---\n")
summary(df$who5_total)
cat("缺失值数量：", sum(is.na(df$who5_total)), "\n")
cat("\n低幸福感（<13）人数：", sum(df$low_wellbeing == 1, na.rm = TRUE), "\n")

# ==========================================
# 6. 合并到 clean_data
# ==========================================
if("who5_total" %in% names(clean_data)) {
  clean_data <- clean_data %>% select(-who5_total)
}
if("low_wellbeing" %in% names(clean_data)) {
  clean_data <- clean_data %>% select(-low_wellbeing)
}

clean_data <- clean_data %>%
  left_join(
    df %>% select(原始序号, who5_total, low_wellbeing),
    by = c("NO" = "原始序号")
  )

cat("\n--- clean_data 中WHO-5幸福感情况 ---\n")
cat("缺失值数量：", sum(is.na(clean_data$who5_total)), "\n")
cat("有效样本数：", sum(!is.na(clean_data$who5_total)), "\n")
cat("低幸福感（<13）人数：", sum(clean_data$low_wellbeing == 1, na.rm = TRUE), "\n")
cat("\n✓ WHO-5幸福感计算完成！\n")
# 将 who5_total 重命名为 well_being
if("who5_total" %in% names(clean_data)) {
  clean_data <- clean_data %>%
    rename(well_being = who5_total)
  cat("已成功将 who5_total 重命名为 well_being\n")
} else {
  cat("未找到 who5_total 列\n")
}
# 加载必要的包
library(openxlsx)

# 设置输出路径（用户桌面）
output_path <- paste0(file.path(.wellbeing_code_dir, "work"), "/")

# 将 df 保存为 Excel 文件
write.xlsx(df, paste0(output_path, "df_cleaned_4087.xlsx"))
cat("已保存 df 到：", paste0(output_path, "df_cleaned.xlsx\n"))

# 将 clean_data 保存为 Excel 文件
write.xlsx(clean_data, paste0(output_path, "clean_data_4087.xlsx"))
cat("已保存 clean_data 到：", paste0(output_path, "clean_data.xlsx\n"))

cat("\n两个数据集已成功导出！\n")

# =============================================================================
# Section 3: finalize_4087_dataset.R
# =============================================================================
suppressPackageStartupMessages({
  library(openxlsx)
})

root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(.wellbeing_data_dir, "4087_analysis_dataset")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

dat <- read.xlsx(file.path(root, "work", "clean_data_4087.xlsx"))
dat$poor_sleep_status <- NULL
dat$hours_in_bed[is.na(dat$bpsqi_s5_efficiency)] <- NA_real_
dat$income_label <- c(
  "≤3,000",
  "3,001–5,000",
  "≥5,001"
)[dat$household_income]

# Official National Bureau of Statistics four-region classification.
eastern_provinces <- c(
  "北京", "天津", "河北", "上海", "江苏",
  "浙江", "福建", "山东", "广东", "海南"
)
central_provinces <- c(
  "山西", "安徽", "江西", "河南", "湖北", "湖南"
)
western_provinces <- c(
  "内蒙古", "广西", "重庆", "四川", "贵州", "云南",
  "西藏", "陕西", "甘肃", "青海", "宁夏", "新疆"
)
northeast_provinces <- c("辽宁", "吉林", "黑龙江")

dat$region <- ifelse(
  dat$province %in% eastern_provinces,
  0L,
  ifelse(
    dat$province %in% central_provinces,
    1L,
    ifelse(
      dat$province %in% western_provinces,
      2L,
      ifelse(dat$province %in% northeast_provinces, 3L, NA_integer_)
    )
  )
)
dat$region_label <- c(
  "Eastern China (East)",
  "Central China (Central)",
  "Western China (West)",
  "Northeast China (Northeast)"
)[dat$region + 1L]

dat$age_group_ge70 <- ifelse(dat$age >= 70, 1L, 0L)
dat$low_wellbeing_sensitivity_le13 <- ifelse(dat$well_being <= 13, 1L, 0L)

# Put age group beside age and keep the original analysis variable order.
original_names <- setdiff(
  names(dat),
  c("age_group_ge70", "low_wellbeing_sensitivity_le13")
)
age_pos <- match("age", names(dat))
ordered_names <- c(
  original_names[seq_len(match("age", original_names))],
  "age_group_ge70",
  original_names[
    (match("age", original_names) + 1):length(original_names)
  ],
  "low_wellbeing_sensitivity_le13"
)
dat <- dat[ordered_names]

dict <- data.frame(
  variable = c(
    "NO", "gender", "age", "age_group_ge70", "province", "region",
    "region_label", "disease_count", "residence_code", "marital_status",
    "marital_label", "number_of_children", "children_label", "smoking_status",
    "smoking_label", "alcohol_intake", "alcohol_label", "household_income",
    "income_label", "self_efficacy", "extraversion", "agreeableness",
    "conscientiousness", "neuroticism", "openness", "family_social_status",
    "bpsqi_s1_quality", "bpsqi_s2_latency", "bpsqi_s3_duration",
    "bpsqi_s4_disturbance", "bpsqi_s5_efficiency", "hours_in_bed",
    "sleep_efficiency_percent", "sleep_quality", "loneliness_score",
    "quality_of_life", "perceived_social_support", "family_health_score",
    "neighbourhood_relationships", "well_being", "low_wellbeing",
    "low_wellbeing_sensitivity_le13"
  ),
  label = c(
    "Original questionnaire identifier",
    "Gender",
    "Age in 2022",
    "Age group",
    "Province of residence",
    "Geographic region",
    "Geographic region label",
    "Number of chronic diseases",
    "Residence type",
    "Marital status",
    "Marital status label",
    "Number of children",
    "Number of children label",
    "Current smoking status",
    "Smoking status label",
    "Current alcohol intake",
    "Alcohol intake label",
    "Monthly household income per capita",
    "Household income label",
    "Self-efficacy score (NGSES-SF)",
    "Extraversion score (BFI-10)",
    "Agreeableness score (BFI-10)",
    "Conscientiousness score (BFI-10)",
    "Neuroticism score (BFI-10)",
    "Openness score (BFI-10)",
    "Perceived family social status",
    "B-PSQI component 1: subjective sleep quality",
    "B-PSQI component 2: sleep latency",
    "B-PSQI component 3: sleep duration",
    "B-PSQI component 4: sleep disturbance",
    "B-PSQI component 5: habitual sleep efficiency",
    "Calculated hours in bed",
    "Validated sleep efficiency percentage",
    "Sleep quality score (B-PSQI)",
    "Loneliness score (T-ILS)",
    "Health-related quality of life (EQ-5D-5L)",
    "Perceived social support (PSSS)",
    "Family health score (FHS-SF)",
    "Neighbourhood relationships",
    "Well-being score (WHO-5)",
    "Low well-being: original R-code definition",
    "Low well-being sensitivity definition: inclusive <=13"
  ),
  type = c(
    "identifier", "integer", "integer", "integer", "text", "integer", "text", "integer",
    "integer", "integer", "text", "integer", "text", "integer", "text", "integer",
    "text", "integer", "text", "integer", "integer", "integer", "integer", "integer",
    "integer", "integer", "integer", "integer", "integer", "integer", "integer", "numeric",
    "numeric", "integer", "integer", "numeric", "integer", "integer", "integer", "integer",
    "integer", "integer"
  ),
  coding_or_range = c(
    "De-identified PBICR-2022 original sequence number",
    "0 = male; 1 = female",
    "2022 - year of birth; range 60-100 in this dataset",
    "0 = 60-69 years; 1 = >=70 years",
    "Province parsed from the reported place of residence",
    "0 = eastern; 1 = central; 2 = western; 3 = northeast",
    "Eastern/Central/Western/Northeast China",
    "0 = none; 1 = one; 2 = two or more",
    "0 = rural; 1 = urban",
    "0 = unmarried/divorced/widowed; 1 = married",
    "Unmarried/Married",
    "0 = none; 1 = one; 2 = two or more",
    "None/One child/Two or more children",
    "0 = non-smoker or former smoker; 1 = current smoker",
    "No/Yes",
    "0 = never or former drinker; 1 = current drinker",
    "No/Yes",
    "1 = ≤3,000 RMB; 2 = 3,001-5,000 RMB; 3 = ≥5,001 RMB",
    "≤3,000/3,001-5,000/≥5,001",
    "Sum of 3 items scored 1-5; range 3-15",
    "Sum of 2 items scored 1-5 with reverse scoring; range 2-10",
    "Sum of 2 items scored 1-5 with reverse scoring; range 2-10",
    "Sum of 2 items scored 1-5 with reverse scoring; range 2-10",
    "Sum of 2 items scored 1-5 with reverse scoring; range 2-10",
    "Sum of 2 items scored 1-5 with reverse scoring; range 2-10",
    "Single item scored 1-7; higher = higher perceived family status",
    "Component score 0-3; higher indicates poorer subjective sleep quality",
    "Component score 0-3; higher indicates longer sleep latency",
    "Component score 0-3; higher indicates shorter sleep duration",
    "Component score 0-3; higher indicates more frequent sleep disturbance",
    "Component score 0-3; higher indicates poorer sleep efficiency; missing if time data invalid",
    "Hours from normalized bedtime to wake time; values <3 or >16 are invalid",
    "Percent sleep efficiency; missing if hours in bed invalid or efficiency >100%",
    "B-PSQI total (0-15) from five components; higher indicates poorer sleep; missing if component 5 is invalid",
    "Sum of 3 items scored 1-3; range 3-9",
    "EQ-5D-5L utility derived from five dimensions with the study code; higher = better",
    "Sum of 3 items scored 1-7; range 3-21",
    "Sum of 10 items scored 1-5 with reverse scoring for items 6, 9 and 10; range 10-50",
    "Single item scored 1-7; higher = better relationships",
    "WHO-5 total from 5 items scored 0-5; range 0-25",
    "Original R code: 1 = WHO-5 total <13; 0 = otherwise",
    "Sensitivity only: 1 = WHO-5 total <=13; 0 = otherwise; not the WHO primary <13 cutoff"
  ),
  stringsAsFactors = FALSE
)

flow <- read.csv(
  file.path(root, "results", "screening_flow_4087.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

flow <- rbind(
  flow,
  data.frame(
    stage = 10,
    description = paste0(
      "Sleep-efficiency score noncomputable ",
      "(hours in bed <3 or >16, or efficiency >100%)"
    ),
    excluded = sum(is.na(dat$sleep_quality)),
    remaining = sum(!is.na(dat$sleep_quality))
  )
)

dat_primary <- dat[complete.cases(dat), , drop = FALSE]
dat_sensitivity <- dat

write_dataset_workbook <- function(data, path) {
  wb <- createWorkbook()
  addWorksheet(wb, "Analysis_Data", gridLines = FALSE)
  writeData(wb, "Analysis_Data", data, withFilter = TRUE, keepNA = FALSE)
  freezePane(wb, "Analysis_Data", firstActiveRow = 2)
  setColWidths(wb, "Analysis_Data", cols = seq_len(ncol(data)), widths = 16)
  addStyle(
    wb, "Analysis_Data",
    createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
    rows = 1, cols = seq_len(ncol(data)), gridExpand = TRUE
  )

  addWorksheet(wb, "Variable_Dictionary", gridLines = FALSE)
  writeData(wb, "Variable_Dictionary", dict, withFilter = TRUE)
  freezePane(wb, "Variable_Dictionary", firstActiveRow = 2)
  setColWidths(wb, "Variable_Dictionary", cols = 1:4, widths = c(28, 42, 16, 72))
  addStyle(
    wb, "Variable_Dictionary",
    createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
    rows = 1, cols = 1:4, gridExpand = TRUE
  )

  addWorksheet(wb, "Screening_Flow", gridLines = FALSE)
  writeData(wb, "Screening_Flow", flow)
  setColWidths(wb, "Screening_Flow", cols = 1:4, widths = c(10, 70, 16, 16))
  addStyle(
    wb, "Screening_Flow",
    createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom"),
    rows = 1, cols = 1:4, gridExpand = TRUE
  )
  saveWorkbook(wb, path, overwrite = TRUE)
}

primary_xlsx <- file.path(
  out_dir, "Wellbeing_Primary_3914_Analysis_Dataset.xlsx"
)
sensitivity_xlsx <- file.path(
  out_dir, "Wellbeing_Sensitivity_MI_4087_Dataset.xlsx"
)
write_dataset_workbook(dat_primary, primary_xlsx)
write_dataset_workbook(dat_sensitivity, sensitivity_xlsx)

write.csv(
  dat_primary,
  file.path(out_dir, "Wellbeing_Primary_3914_Analysis_Data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8",
  na = ""
)
write.csv(
  dat_sensitivity,
  file.path(out_dir, "Wellbeing_Sensitivity_MI_4087_Data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8",
  na = ""
)
write.csv(
  dict,
  file.path(out_dir, "Variable_Dictionary_4087.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  flow,
  file.path(out_dir, "Screening_Flow_30505_to_3914.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
file.copy(
  file.path(root, "results", "excluded_records_30505_to_4087.csv"),
  file.path(out_dir, "Excluded_Records_30505_to_4087.csv"),
  overwrite = TRUE
)
file.copy(
  file.path(root, "work", "build_4087_cohort.py"),
  file.path(out_dir, "Screening_Code_4087.py"),
  overwrite = TRUE
)

# Remove ambiguous preliminary filenames so only the two defined datasets remain.
unlink(
  file.path(
    out_dir,
    c(
      "Wellbeing_4087_Analysis_Dataset.xlsx",
      "Wellbeing_4087_Analysis_Data.csv",
      "Screening_Flow_4087.csv"
    )
  )
)

cat("Primary rows:", nrow(dat_primary), "Columns:", ncol(dat_primary), "\n")
cat("Primary missing cells:", sum(is.na(dat_primary)), "\n")
cat("Sensitivity rows:", nrow(dat_sensitivity), "Columns:", ncol(dat_sensitivity), "\n")
cat("Sensitivity missing sleep-quality cells:", sum(is.na(dat_sensitivity$sleep_quality)), "\n")
cat("Low well-being (<13):", sum(dat_primary$low_wellbeing == 1), "\n")
cat("Low well-being sensitivity (<=13):", sum(dat_primary$low_wellbeing_sensitivity_le13 == 1), "\n")
cat("Output:", out_dir, "\n")

# =============================================================================
# Section 4: export_complete_exclusion_register.R
# =============================================================================
root <- Sys.getenv("WELLBEING_PROJECT_DIR", unset = .wellbeing_code_dir)
out_dir <- file.path(root, "results")
dataset_dir <- file.path(.wellbeing_data_dir, "4087_analysis_dataset")

excluded <- read.csv(
  file.path(out_dir, "excluded_records_30505_to_4087.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
sensitivity <- read.csv(
  file.path(dataset_dir, "Wellbeing_Sensitivity_MI_4087_Data.csv"),
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)

sleep_excluded <- sensitivity[is.na(sensitivity$sleep_quality), c("NO", "age")]
stopifnot(nrow(sleep_excluded) == 173L)
sleep_rows <- data.frame(
  original_id = sleep_excluded$NO,
  age_2022 = sleep_excluded$age,
  exclusion_stage = 10L,
  exclusion_reason = paste0(
    "Sleep-efficiency score noncomputable ",
    "(hours in bed <3 or >16, or efficiency >100%)"
  ),
  stringsAsFactors = FALSE
)

complete <- rbind(excluded, sleep_rows)
stopifnot(
  nrow(complete) == 30505L - 3914L,
  !anyDuplicated(complete$original_id)
)
write.csv(
  complete,
  file.path(out_dir, "Excluded_Records_30505_to_3914.csv"),
  row.names = FALSE, fileEncoding = "UTF-8"
)
cat(
  "Complete excluded register:", nrow(complete), "records;",
  sum(complete$exclusion_stage == 10L), "sleep-efficiency exclusions.\n"
)
