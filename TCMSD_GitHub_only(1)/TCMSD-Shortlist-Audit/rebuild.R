base <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
for (folder in c("schematic",paste0("fig",1:4))) {
 setwd(file.path(base,"source",folder))
 f <- list.files(pattern="[.]R$")
 stopifnot(length(f)==1,system2(file.path(R.home("bin"), "Rscript"), c("--vanilla",f))==0)
}

