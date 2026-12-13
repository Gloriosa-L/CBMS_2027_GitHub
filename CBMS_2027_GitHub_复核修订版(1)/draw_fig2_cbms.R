#!/usr/bin/env Rscript
# Run from anywhere with Rscript --vanilla path/to/draw_fig2_cbms.R [output_directory].
library(grid)

script <- sub('^--file=', '', grep('^--file=',commandArgs(FALSE),value=TRUE)[1])
root <- if(is.na(script)) getwd() else dirname(normalizePath(script,winslash='/'))
args <- commandArgs(trailingOnly=TRUE)
out <- if(length(args)) args[1] else file.path(root,'figures')
dir.create(out,recursive=TRUE,showWarnings=FALSE)
metrics <- read.csv(file.path(root,'data','formal_metrics.csv'),fileEncoding='UTF-8-BOM')
paired <- read.csv(file.path(root,'data','formal_paired.csv'),fileEncoding='UTF-8-BOM')
models <- c('ZY-BERT','MacBERT')
method_direct <- c('ZY_BERT_all_layers','MacBERT_direct')
method_final <- c('ZY_BERT_repair','MacBERT_repair')
comparisons <- paste(method_final,'vs',method_direct)
bands <- c('low','mid','high','all')
band_names <- c('Low','Middle','High','Overall')
seed <- 6791
metrics <- subset(metrics,seed==6791 & subset=='official')
paired <- subset(paired,seed==6791 & subset=='official' & comparison %in% comparisons)
stopifnot(nrow(paired)==8)
bands_for <- function(i) {
  m <- paired[paired$comparison==comparisons[i],]
  m[match(bands,m$group),]
}
flow_for <- function(i) {
  m <- bands_for(i)
  m <- m[m$group=='all',]
  d <- metrics[metrics$method==method_direct[i],]
  f <- metrics[metrics$method==method_final[i],]
  stopifnot(nrow(d)==1,nrow(f)==1,d$n==m$n,f$n==m$n,d$top1==f$top1,
            d$top5+m$top5_gain-m$top5_loss==f$top5)
  v <- c(stay=d$top5-m$top5_loss,recovered=m$top5_gain,displaced=m$top5_loss,
         miss=d$n-d$top5-m$top5_gain)
  stopifnot(sum(v)==m$n,all(v>=0))
  list(direct=d$top5,final=f$top5,
       net=m$top5_gain-m$top5_loss,n=m$n)
}
for(i in seq_along(models)) {
  p <- bands_for(i)
  stopifnot(identical(p$group,bands),sum(p$n[1:3])==p$n[4],
            sum(p$top5_gain[1:3])==p$top5_gain[4],sum(p$top5_loss[1:3])==p$top5_loss[4],
            all(abs(p$top5_delta_pp-100*(p$top5_gain-p$top5_loss)/p$n)<1e-9),
            all(p$top5_ci_low<=p$top5_delta_pp),all(p$top5_ci_high>=p$top5_delta_pp))
}
flows <- lapply(seq_along(models),flow_for)

W <- 182
H <- 116
C <- list(ink='#153451',muted='#546D80',blue='#2E5A88',navy='#185478',teal='#2E8B6E',
          rust='#C05A2E',white='#FFFFFF',line='#ABC0CD',stay='#C6D4DF',miss='#DFE7EE',
          sky='#EFF5F9',mint='#E0F1EB',peach='#F8E9E0')
X <- function(x) unit(x,'mm')
Y <- function(y) unit(H-y,'mm')
fmt <- function(n) format(n,big.mark=',',trim=TRUE,scientific=FALSE)
txt <- function(s,x,y,size=7.4,color=C$ink,bold=FALSE,align='left') {
  grid.text(s,X(x),Y(y),just=align,gp=gpar(fontsize=max(8,size),col=color,fontfamily='Arial',
                                      fontface=if(bold) 'bold' else 'plain',lineheight=1.02))
}
rect <- function(x,y,w,h,fill,edge=NA,r=0) {
  g <- gpar(col=edge,fill=fill,lwd=.67)
  if(r>0) grid.roundrect(X(x+w/2),Y(y+h/2),X(w),X(h),r=X(r),gp=g)
  else grid.rect(X(x+w/2),Y(y+h/2),X(w),X(h),gp=g)
}
line <- function(x,y,color=C$line,lwd=.75,dash=1) {
  grid.lines(X(x),Y(y),gp=gpar(col=color,lwd=lwd,lty=dash,lineend='round'))
}
dot <- function(x,y,r,color) {
  grid.circle(X(x),Y(y),X(r),gp=gpar(col=NA,fill=color))
}
triangle <- function(x,y,up,color) {
  dy <- if(up) c(.55,.55,-.68) else c(-.55,-.55,.68)
  grid.polygon(X(x+c(-.68,.68,0)),Y(y+dy),gp=gpar(col=NA,fill=color))
}
panel <- function(x,w,id,title) {
  rect(x,3.0,w,110.0,C$white,C$line,1.26)
  rect(x,3.0,w,6.65,C$navy,r=1.24)
  rect(x,6.35,w,3.30,C$navy)
  txt(id,x+2.4,6.31,8.7,C$white,TRUE)
  txt(title,x+7.1,6.31,8.4,C$white,TRUE)
}

forest <- function() {
  panel(4,102,'a','Paired Top-5 change by training frequency')
  txt(sprintf('Official TCM-SD test  |  seed %d  |  paired within checkpoint',seed),7.1,13.6,7.15,C$muted)
  x <- function(pp) 32.4+(pp+1.4)/41.4*34.8
  rows <- list(c(30.25,38.25,46.25,55.0),c(70.65,78.65,86.65,95.4))
  for(y in c(rows[[1]][4],rows[[2]][4])) rect(6.8,y-3.35,96.2,6.7,C$sky,r=.4)
  txt('Band',7.1,20.1,7.15,C$muted,TRUE)
  txt('Change (pp) [95% CI]',68.7,20.1,7.05,C$muted,TRUE)
  txt('n',102.5,20.1,7.0,C$muted,TRUE,'right')
  for(k in c(10,20,30,40)) line(rep(x(k),2),c(24.5,100.25),'#DCE6ED',.54)
  line(rep(x(0),2),c(24.45,100.25),'#6F899C',.82,2)
  for(i in seq_along(models)) {
    p <- bands_for(i)
    yy <- rows[[i]]
    color <- c(C$teal,C$teal)[i]
    txt(models[i],7.1,yy[1]-4.35,7.7,color,TRUE)
    for(j in seq_along(yy)) {
      m <- p[j,]
      y <- yy[j]
      all <- m$group=='all'
      before <- metrics[metrics$method==method_direct[i],]
      column <- c('low_top5','mid_top5','high_top5','top5')[j]
      hits <- before[[column]]
      tag <- band_names[j]
      txt(sprintf('%s to %s',fmt(hits),fmt(hits+m$top5_gain-m$top5_loss)),
          27.9,y+2.50,8.0,C$muted,all,'right')
      txt(tag,7.1,y-1.4,7.05,C$ink,all)
      line(x(c(m$top5_ci_low,m$top5_ci_high)),rep(y,2),color,if(all) 1.30 else 1.02)
      for(k in c(m$top5_ci_low,m$top5_ci_high)) line(rep(x(k),2),y+c(-1.05,1.05),color,.75)
      if(i==1) dot(x(m$top5_delta_pp),y,if(j==1 || all) .76 else .53,color)
      else rect(x(m$top5_delta_pp)-.54,y-.54,1.08,1.08,color)
      txt(sprintf('%+.2f [%.2f, %.2f]',m$top5_delta_pp,m$top5_ci_low,m$top5_ci_high),
          68.7,y,7.0,color,all)
      txt(fmt(m$n),102.5,y,7.05,C$ink,all,'right')
    }
  }
  line(x(c(0,40)),rep(100.25,2),'#829DAD',.70)
  for(k in c(0,10,20,30,40)) {
    line(rep(x(k),2),c(100.25,101.34),'#829DAD',.70)
    txt(k,x(k),103.0,7.0,C$muted,align='centre')
  }
  txt('Training frequency: low <=19, middle 20-139, high >139.',7.1,109.1,7.0,C$muted)
}

case_changes <- function() {
  panel(109,69,'b','Which records changed Top-5 status?')
  triangle(113.4,14.3,FALSE,C$rust)
  txt('Hit to miss',115.2,14.3,8,C$rust,TRUE)
  triangle(143.4,14.3,TRUE,C$teal)
  txt('Miss to hit',145.2,14.3,8,C$teal,TRUE)
  x <- function(count) 132+.42*count
  ticks <- seq(-25,100,by=25)
  for(i in seq_along(models)) {
    p <- bands_for(i)
    r <- flows[[i]]
    y <- c(21.5,62.5)[i]
    txt(models[i],112.4,y,8.2,C$ink,TRUE)
    for(k in ticks) {
      line(rep(x(k),2),y+c(4.2,25),if(k==0) C$muted else '#DCE6ED',
           if(k==0) .78 else .50)
    }
    for(j in 1:3) {
      yy <- y+7+(j-1)*7.1
      gain <- p$top5_gain[j]
      loss <- p$top5_loss[j]
      txt(band_names[j],112.0,yy,8,C$ink)
      if(loss>0) rect(x(-loss),yy-1.27,x(0)-x(-loss),2.54,C$rust)
      if(gain>0) rect(x(0),yy-1.27,x(gain)-x(0),2.54,C$teal)
      txt(loss,x(-loss)-1.0,yy,8,C$rust,TRUE,'right')
      txt(gain,x(gain)+1.1,yy,8,C$teal,TRUE)
    }
    rect(112.2,y+26,62.5,10.3,C$sky,r=.55)
    txt(sprintf('Net: %d recovered - %d displaced = %+d',p$top5_gain[4],p$top5_loss[4],r$net),
        114,y+28.7,8,C$ink,TRUE)
    txt(sprintf('Top-5 hits: %s to %s',fmt(r$direct),fmt(r$final)),
        114,y+33.4,8,C$muted)
  }
  line(x(range(ticks)),rep(101,2),C$line,.72)
  for(k in ticks) {
    line(rep(x(k),2),c(101,102),C$muted,.65)
    txt(k,x(k),104.3,8,C$muted,align='centre')
  }
  txt('Changed records (count)',145,109,8,C$muted,align='centre')
}

draw <- function() {
  grid.newpage()
  rect(0,0,W,H,C$white)
  forest()
  case_changes()
}
for(ext in c('pdf','eps','svg','png','tiff','gray')) {
  file <- file.path(out,paste0('fig2_paired.',if(ext=='gray') 'gray.tiff' else ext))
  switch(ext,pdf=cairo_pdf(file,width=W/25.4,height=H/25.4),
         eps=cairo_ps(file,width=W/25.4,height=H/25.4,onefile=FALSE),
         svg=svg(file,width=W/25.4,height=H/25.4),
         tiff=tiff(file,width=W,height=H,units='mm',res=300,compression='lzw',type='cairo'),
         gray=tiff(file,width=W,height=H,units='mm',res=600,compression='lzw',type='cairo'),
         png=png(file,width=W,height=H,units='mm',res=390,type='cairo'))
  draw()
  invisible(dev.off())
}
message('Fig. 2 exported; stratum totals, interval ordering and paired flows verified.')
