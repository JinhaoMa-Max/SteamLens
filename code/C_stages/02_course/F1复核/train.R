source("models.R",encoding="UTF-8")
dir.create("folds",showWarnings=FALSE)
tasks=expand.grid(k=1:5,mode=modes,stringsAsFactors=FALSE)
tasks=tasks[order(match(tasks$mode,c("nested","broad","info","price","logistic","bayes","no_tags","odds"))),]
cl=parallel::makeCluster(4,outfile="fit.log")
parallel::clusterEvalQ(cl,{source("models.R",encoding="UTF-8");NULL})
tryCatch(print(parallel::parLapplyLB(cl,split(as.matrix(tasks),seq_len(nrow(tasks))),job,chunk.size=1)),finally=parallel::stopCluster(cl))
source("select.R",encoding="UTF-8")
