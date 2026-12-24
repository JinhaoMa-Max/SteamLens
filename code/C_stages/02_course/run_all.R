# 在 RStudio 用 Source 运行，或在本目录运行 Rscript --vanilla run_all.R
arg=grep("^--file=",commandArgs(),value=TRUE)
if(length(arg)) setwd(dirname(normalizePath(sub("^--file=","",arg[1])))) else if(!is.null(sys.frame(1)$ofile)) setwd(dirname(normalizePath(sys.frame(1)$ofile)))
stopifnot(file.exists("../../../data/A_split.csv"))
for(script in c("01_logistic.R","02_continuous.R","03_diagnostics.R","04_compare.R","05_verify.R")){
  message(script)
  source(script,encoding="UTF-8")
}
