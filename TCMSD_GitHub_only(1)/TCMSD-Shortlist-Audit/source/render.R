# Shared grid renderer. Panel functions executed independently before assembly.
dest=file.path(dirname(dirname(homeDir)),"figures")
dir.create(file.path(dest,"panels"),recursive=TRUE,showWarnings=FALSE)
stopifnot(length(panels)==length(paint))
for(i in c(seq_along(panels),0)){
 r=if(i>0) panels[[i]] else c(0,0,dims)
 outname=if(i>0)file.path(dest,"panels",paste0(name,"_",names(panels)[i])) else file.path(dest,name)
 cairo_pdf(paste0(outname,".pdf"),width=r[3]/72,height=r[4]/72,bg='white',family='Arial')
 grid.newpage()
 pushViewport(viewport(x=unit(-r[1],"bigpts"),y=unit(r[2]+r[4]-dims[2],"bigpts"),
  just=c("left","bottom"),width=unit(dims[1],"bigpts"),height=unit(dims[2],"bigpts")))
 for(k in if(i>0)i else seq_along(paint))paint[[k]]()
 if(i==0 && exists("separators",inherits=FALSE)) separators()
 popViewport();invisible(dev.off())
}

