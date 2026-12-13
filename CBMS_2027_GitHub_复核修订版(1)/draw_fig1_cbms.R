#!/usr/bin/env Rscript
# Rscript --vanilla draw_fig1_cbms.R [output_directory]
library(grid)

args <- commandArgs(trailingOnly=TRUE)
script <- sub('^--file=', '', grep('^--file=', grep('^--file=',commandArgs(FALSE),value=TRUE), value=TRUE)[1])
root <- if(is.na(script)) getwd() else dirname(normalizePath(script,winslash='/'))
out <- if(length(args)) args[1] else file.path(root,'figures')
dir.create(out,recursive=TRUE,showWarnings=FALSE)
temperatures <- c(1.20,.20,.85)
bge <- read.csv(file.path(root,'data','schematic_v4_bge.csv'),row.names='arm')
bge_hits <- bge['weakest_same_settings','hits']
stopifnot(bge_hits==bge['consensus_protected','hits'])

# All probabilities are constructed. These are after temperature scaling.
# The mass in Other is distributed evenly over the 141 unshown labels.
labels <- c('A','B','C','D','E','G','F','Other')
scores <- rbind(c(.30,.15,.13,.11,.10,.08,.07,.06),
                c(.18,.13,.10,.09,.06,.04,.26,.14),
                c(.22,.14,.12,.09,.05,.04,.20,.14))
colnames(scores) <- labels
weights <- c(.40,.45,.15)
mix <- setNames(as.numeric(crossprod(weights,scores)), labels)
shown <- labels[1:7]
full_scores <- cbind(scores[,shown],matrix(scores[,'Other']/141,nrow=3,ncol=141,
                                           dimnames=list(NULL,paste0('Other_',seq_len(141)))))
full_mix <- setNames(as.numeric(crossprod(weights,full_scores)),colnames(full_scores))
direct <- colnames(full_scores)[order(full_scores[1,],decreasing=TRUE)]
revised <- c(direct[1],setdiff(names(sort(full_mix,decreasing=TRUE)),direct[1])[1:4])
stopifnot(ncol(full_scores)==148,all(abs(rowSums(full_scores)-1)<1e-10),
          match('F',direct)==7,colnames(full_scores)[which.max(full_scores[2,])]=='F',
          identical(revised,c('A','F','B','C','D')),abs(mix['F']-.175)<1e-10)

W <- 182
H <- 78
offset_x <- 0
offset_y <- 0
y_scale <- 1
ink <- '#153451'; muted <- '#546D80'; rule <- '#ABBFCB'; blue <- '#2E5A88'
teal <- '#2E8B6E'; rust <- '#C05A2E'; sky <- '#E8F2F9'; frost <- '#F3F7FA'
mint <- '#E2F2ED'; peach <- '#F9EAE3'; white <- '#FFFFFF'; gold <- '#8F601D'; cream <- '#FFF4DC'
X <- function(x) unit(x,'mm')
PX <- function(x) X(offset_x+x)
Y <- function(y) unit(H-offset_y-y*y_scale,'mm')

txt <- function(s,x,y,size=7.4,col=ink,bold=FALSE,align='left') {
  grid.text(s,PX(x),Y(y),just=align,gp=gpar(fontfamily='Arial',fontsize=max(8,size),col=col,
                                        lineheight=1.01,fontface=if(bold) 'bold' else 'plain'))
}
box <- function(x,y,w,h,fill=white,edge=NA,r=.7,dash=1) {
  if(r>0) grid.roundrect(PX(x+w/2),Y(y+h/2),X(w),X(h*y_scale),r=X(r),
                        gp=gpar(fill=fill,col=edge,lwd=.72,lty=dash))
  else grid.rect(PX(x+w/2),Y(y+h/2),X(w),X(h*y_scale),gp=gpar(fill=fill,col=edge,lwd=.72,lty=dash))
}
link <- function(x,y,col=rule,head=FALSE,dash=1,lwd=.85) {
  arr <- if(head) grid::arrow(type='closed',length=X(1.20)) else NULL
  grid.lines(PX(x),Y(y),arrow=arr,gp=gpar(col=col,fill=col,lwd=lwd,lty=dash,
                                      lineend='round',linejoin='round'))
}
star <- function(x,y,col=gold,r=1.02) {
  t <- pi/2+seq(0,9)*pi/5
  v <- rep(c(r,r*.44),5)
  grid.polygon(PX(x+v*cos(t)),Y(y-v*sin(t)),gp=gpar(fill=col,col=NA))
}
lock <- function(x,y,col=white) {
  a <- seq(pi,0,length.out=20)
  link(x+.64*cos(a),y-.18-.70*sin(a),col,lwd=.94)
  box(x-1.09,y-.22,2.18,1.56,col,r=.26)
}
mark <- function(x,y,up,col) {
  offset <- if(up) c(.56,.56,-.61) else c(-.56,-.56,.61)
  grid.polygon(PX(x+c(-.67,.67,0)),Y(y+offset),gp=gpar(fill=col,col=NA))
}
panel <- function(y,h,id,title,col,width=85.5) {
  header <- 6.35/y_scale
  box(1.7,y,width,h,white,col,1.45)
  box(1.7,y,width,header,col,r=1.4)
  box(1.7,y+header/2,width,header/2,col,r=0)
  txt(id,4.0,y+header/2,8.4,white,TRUE)
  txt(title,9.15,y+header/2,8.35,white,TRUE)
}

inputs <- function() {
  panel(1.7,50.7,'a','Three scoring channels, one label set',blue)
  txt('Two fields',5.15,11.55,7.1,muted,TRUE)
  txt('Score source',32.2,11.55,7.1,muted,TRUE)
  txt('Temperature',61.0,11.55,7.1,muted,TRUE)
  for(i in 1:2) {
    y <- c(16.1,24.65)[i]
    box(5.2,y,21.82,6.35,frost,rule,.76)
    txt(c('Chief complaint','Present illness')[i],16.11,y+3.18,7.0,ink,TRUE,'centre')
    link(c(27.02,29.5),rep(y+3.18,2),blue)
  }
  link(rep(29.5,2),c(17.8,31.95),blue)
  ys <- c(17.8,24.87,31.95)
  for(i in seq_along(ys)) {
    y <- ys[i]
    link(c(29.5,32.0),rep(y,2),blue,TRUE)
    box(32.25,y-2.71,23.35,5.42,sky,rule,.65)
    txt(c('BERT + CLS','Character SVC','Character SGD')[i],43.92,y,7.1,ink,TRUE,'centre')
    link(c(55.6,57.05),rep(y,2),blue)
    txt(expression(z[0],z[1],z[2])[i],58.5,y,7.2,blue,align='centre')
    link(c(60.05,61.22),rep(y,2),blue)
    box(61.25,y-2.48,14.58,4.96,white,rule,.55)
    txt(sprintf('T = %.2f',temperatures[i]),68.54,y,7.05,blue,TRUE,'centre')
    link(c(75.84,78.2),rep(y,2),blue)
    txt(expression(p[0],p[1],p[2])[i],79.7,y,7.2,blue,align='centre')
    link(c(81.15,84.1),rep(y,2),blue)
  }
  link(c(84.1,84.1,81.3),c(ys[1],40.54,40.54),blue,TRUE)
  box(5.2,36.55,75.9,7.98,sky,blue,.80)
  txt(expression(paste(s(c)==log(plain(max)(epsilon,sum(w[j]*p[j](c))))-lambda*log(1+n[c]))),
      7.05,40.48,7.45,ink)
  txt('Eq. (1)',79.3,40.48,7.0,blue,align='right')
  link(rep(43.25,2),c(44.54,46.01),blue,TRUE)
  box(5.2,46.18,78.5,4.35,ink,r=.61)
  txt('Shared label set: 148 syndromes',44.45,48.36,7.05,white,TRUE,'centre')
}

small_seats <- function(x,y,items,final=FALSE) {
  for(i in seq_along(items)) {
    s <- items[i]
    fill <- if(i==1) ink else if(s=='F') mint else if(s=='E') peach else sky
    edge <- if(i==1) ink else if(s=='F') teal else if(s=='E') rust else rule
    col <- if(i==1) white else if(s=='F') teal else if(s=='E') rust else ink
    left <- x+(i-1)*6.96
    box(left,y,6.0,5.55,fill,edge,.54)
    txt(s,left+if(i==1) 4.08 else 3.0,y+2.81,7.3,col,TRUE,'centre')
    if(i==1) lock(left+1.6,y+2.6)
    if(s=='F' && final) star(left+3.0,y-1.65,gold,.79)
  }
}

fusion <- function() {
  panel(54.85,73.9,'b','Same record, two five-label shortlists',teal)
  txt('Synthetic reference, same five-seat budget',5.2,64.25,7.1,muted)
  txt('Direct Top-5',5.2,68.75,7.35,blue,TRUE)
  txt('Fused Top-5',49.95,68.75,7.35,teal,TRUE)
  small_seats(5.2,73.3,direct[1:5])
  small_seats(49.95,73.3,revised,TRUE)
  link(c(40.1,48.7),rep(76.1,2),teal,TRUE)
  star(6.05,83.08,gold,.90)
  txt('F: reference at direct rank 7',7.8,83.08,7.0,gold)
  mark(57.85,83.08,FALSE,rust)
  txt('E: rank 5 exits',59.5,83.08,7.0,rust)
  txt('A stays first in both lists',5.2,87.12,7.0,ink,TRUE)

  link(rep(44.5,2),c(76.1,86.0),teal)
  grid.circle(PX(44.5),Y(76.1),X(.43),gp=gpar(fill=teal,col=NA))
  link(c(44.5,44.5,24.1,24.1),c(86.0,89.4,89.4,92.0),teal,TRUE)
  link(c(44.5,44.5,64.7,64.7),c(86.0,89.4,89.4,92.0),rust,TRUE,2)
  box(5.2,92.2,37.8,12.4,mint,'#A6C7BB',.78)
  box(45.7,92.2,38.0,12.4,peach,'#D3AA99',.78)
  txt('Reference is F',24.1,94.95,7.0,teal,align='centre')
  txt('If the reference were E',64.7,94.95,7.0,rust,align='centre')
  mark(15.15,99.02,TRUE,teal)
  mark(52.25,99.02,FALSE,rust)
  txt('Recovery',24.1,99.02,7.45,teal,TRUE,'centre')
  txt('Displacement',64.7,99.02,7.45,rust,TRUE,'centre')
  txt('Miss to hit',24.1,102.24,7.0,teal,align='centre')
  txt('Hit to miss',64.7,102.24,7.0,rust,align='centre')

  link(c(83.91,85.37,85.37,83.80),c(76.08,76.08,113.1,113.1),blue,TRUE,2)
  box(5.2,108.42,78.5,16.5,frost,blue,.75,2)
  txt('Optional high-frequency replacement',7.2,111.20,7.45,blue,TRUE)
  txt('Eqs. (4)-(5)',81.5,111.20,7.0,blue,align='right')
  txt('Rear seats only: donor protection vs last-seat rule',7.2,116.0,7.0,ink)
  txt(sprintf('Matched BGE controls (Fig. 3): %s hits each',format(bge_hits,big.mark=',')),
      7.2,120.80,7.0,muted)
}


accounting <- function() {
  panel(79,31,'c','From individual shortlist changes to net Top-5 gain',blue,width=178.6)
  before <- c(rep(TRUE,5),FALSE,FALSE,TRUE,FALSE,FALSE)
  after <- c(rep(TRUE,7),FALSE,FALSE,FALSE)
  gained <- !before & after
  lost <- before & !after
  txt('Worked example: 10 synthetic records',6.1,89,8,ink,TRUE)
  box(76,87.6,2.8,2.8,blue,blue,.3)
  txt('Hit',79.8,89,8,muted)
  box(87,87.6,2.8,2.8,white,rule,.3)
  txt('Miss',90.8,89,8,muted)
  for(i in seq_along(before)) {
    x <- 24.7+(i-1)*6.65
    col <- if(gained[i]) teal else if(lost[i]) rust else blue
    edge <- if(gained[i]||lost[i]) col else rule
    if(gained[i]||lost[i]) link(rep(x,2),c(96.6,100.2),col,TRUE,lwd=1.05)
    box(x-1.8,93.0,3.6,3.6,if(before[i]) col else white,edge,.40)
    box(x-1.8,100.2,3.6,3.6,if(after[i]) col else white,edge,.40)
  }
  txt('Direct',6.1,94.8,8,ink,TRUE)
  txt('Revised',6.1,102,8,ink,TRUE)
  txt(sprintf('%d / %d',sum(before),length(before)),96,94.8,8,ink,TRUE,'right')
  txt(sprintf('%d / %d',sum(after),length(after)),96,102,8,ink,TRUE,'right')
  link(c(100,106),rep(98.5,2),blue,TRUE)
  mark(111.2,94.8,TRUE,teal)
  txt(sprintf('%d recovered',sum(gained)),113,94.8,8,teal,TRUE)
  mark(111.2,102,FALSE,rust)
  txt(sprintf('%d displaced',sum(lost)),113,102,8,rust,TRUE)
  box(138,88,38,18.9,sky,rule,.72)
  txt(expression(paste('Net (pp) = 100 ',(g-d)/N)),
      157,93.3,8,ink,align='centre')
  delta <- 100*(sum(gained)-sum(lost))/length(before)
  txt(sprintf('100 x (%d - %d) / %d = %+g pp',sum(gained),sum(lost),length(before),delta),
      157,100.8,8,ink,TRUE,'centre')
  txt('Each column follows the same record through both lists.',6.1,107,8,muted)
}

place <- function(draw_panel,x,top,source_top,scale=1) {
  offset_x <<- x
  offset_y <<- top-source_top*scale
  y_scale <<- scale
  on.exit({
    offset_x <<- 0
    offset_y <<- 0
    y_scale <<- 1
  })
  draw_panel()
}

draw <- function() {
  grid.newpage()
  box(0,0,W,H,r=0)
  place(inputs,0,1.9,1.7,73.9/50.7)
  place(fusion,93.1,1.9,54.85)
}

for(ext in c('pdf','eps','svg','png','tiff','gray')) {
  file <- file.path(out,paste0('fig1_shortlist.',if(ext=='gray') 'gray.tiff' else ext))
  switch(ext,pdf=cairo_pdf(file,width=W/25.4,height=H/25.4),
         eps=cairo_ps(file,width=W/25.4,height=H/25.4,onefile=FALSE),
         svg=svg(file,width=W/25.4,height=H/25.4),
         tiff=tiff(file,width=W,height=H,units='mm',res=300,compression='lzw',type='cairo'),
         gray=tiff(file,width=W,height=H,units='mm',res=600,compression='lzw',type='cairo'),
         png=png(file,width=W,height=H,units='mm',res=380,type='cairo'))
  draw()
  invisible(dev.off())
}
message('Full-width Fig. 1 exported. Rank 7, SVC rank 1, and final slate verified.')
