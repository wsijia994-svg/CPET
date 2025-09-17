# 用带预编译二进制包的 R 环境（构建快、稳定）
FROM rocker/r2u:jammy

# 安装需要的 R 包（plumber / tidymodels / kernlab）
RUN apt-get update && apt-get install -y \
    r-cran-plumber r-cran-tidymodels r-cran-kernlab && \
    apt-get clean && rm -rf /var/lib/apt/lists/*

# 确保 hardhat 版本足够新（之前你遇到过版本要求）
RUN install2.r --error hardhat

# 把你的代码和模型拷进容器
WORKDIR /app
COPY plumber.R final_svm.rds svm_meta.rds ./

# 平台常用的端口变量
ENV PORT=8000
EXPOSE 8000

# 启动 plumber：监听 0.0.0.0，并读取平台注入的 PORT
CMD ["R","-e","pr <- plumber::plumb('plumber.R'); pr$run(host='0.0.0.0', port=as.numeric(Sys.getenv('PORT','8000')) )"]
