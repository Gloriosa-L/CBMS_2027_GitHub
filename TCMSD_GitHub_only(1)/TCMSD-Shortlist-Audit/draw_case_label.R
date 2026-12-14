library(grid)
h <- enc2utf8(intToUtf8(c(24515L,33086L,20004L,34394L,35777L)))
args <- commandArgs(trailingOnly=TRUE)
out <- if(length(args)) args[1] else 'figures'
dir.create(out,recursive=TRUE,showWarnings=FALSE)
font <- if(length(args)>1) args[2] else 'Microsoft YaHei'
cairo_pdf(file.path(out,'heart_spleen_han.pdf'),width=16.7/25.4,height=4.0/25.4,bg='transparent')
grid.text(h,gp=gpar(fontfamily=font,fontsize=9.0))
invisible(dev.off())
