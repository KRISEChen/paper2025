# 设置下载路径（请修改为你想要的本地路径）
setwd("E:/土地利用")
download_dir <- "E:/土地利用"  # Windows示例路径
# download_dir <- "~/GLCLU_2019_data"  # Mac/Linux示例路径

# 创建目录（如果不存在）
if (!dir.exists(download_dir)) {
  dir.create(download_dir, recursive = TRUE)
}

# 文件URL列表
# file_urls <- c(
# "https://storage.googleapis.com/earthenginepartners-hansen/GLCLU_2019/strata/00N_000E.tif",
# "https://storage.googleapis.com/earthenginepartners-hansen/GLCLU_2019/strata/00N_010E.tif",
  # ... 这里放入你提供的所有URL ...
# "https://storage.googleapis.com/earthenginepartners-hansen/GLCLU_2019/strata/80N_170W.tif"
# )

# 由于URL数量很多，建议先保存为文本文件再读取
# writeLines(file_urls, "新建文本文档.txt")  # 可选：保存URL列表
file_urls <- readLines("新建文本文档.txt") # 可选：从文件读取

# 下载函数
if (!require("httr")) install.packages("httr")
library(httr)

download_files <- function(urls, dest_dir) {
  for (url in urls) {
    file_name <- basename(url)
    dest_path <- file.path(dest_dir, file_name)
    
    if (!file.exists(dest_path)) {
      tryCatch({
        GET(url, write_disk(dest_path, overwrite = TRUE))
        message("成功下载: ", file_name)
        Sys.sleep(1)
      }, error = function(e) {
        message("下载失败: ", file_name, " - ", e$message)
      })
    } else {
      message("文件已存在，跳过: ", file_name)
    }
  }
}

download_files(file_urls, download_dir)

# 执行下载
download_files(file_urls, download_dir)

message("下载完成！文件保存在: ", download_dir)
  
  