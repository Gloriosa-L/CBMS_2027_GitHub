#!/usr/bin/env Rscript
library(grid)

args <- commandArgs(trailingOnly=TRUE)
script_arg <- grep('^--file=',commandArgs(FALSE),value=TRUE)
home <- if(length(script_arg)) dirname(normalizePath(sub('^--file=','',script_arg[1]),winslash='/')) else getwd()
out <- if(length(args)) args[1] else home
dir.create(out,recursive=TRUE,showWarnings=FALSE)
read_data <- function(name) read.csv(file.path(home,'data',name),fileEncoding='UTF-8-BOM')
paired <- read_data('bge_paired.csv')
metrics <- read_data('bge_metrics.csv')
funnel <- read_data('bge_funnel.csv')

arms <- c('single_frequency','three_ordinary','three_frequency','consensus_protected','consensus_protected')
baselines <- c('anchor','anchor','anchor','three_frequency','weakest_same_settings')
rows <- do.call(rbind,lapply(seq_along(arms),function(i) {
  row <- paired[paired$subset=='official' & paired$band=='all' & paired$k==5 &
                  paired$arm==arms[i] & paired$baseline==baselines[i],]
  stopifnot(nrow(row)==1)
  row
}))
metric <- function(arm) {
  row <- metrics[metrics$subset=='official' & metrics$arm==arm,]
  stopifnot(nrow(row)==1)
  row
}
baseline_hits <- vapply(baselines,function(arm) metric(arm)$top5,integer(1))
arm_hits <- vapply(arms,function(arm) metric(arm)$top5,integer(1))
stopifnot(all(rows$n==5486),all(rows$gains-rows$losses==rows$net),
          all(arm_hits-baseline_hits==rows$net),
          max(abs(rows$delta_pp-100*rows$net/rows$n))<1e-10,
          all(rows$ci_low_pp<=rows$delta_pp),all(rows$delta_pp<=rows$ci_high_pp),
          rows$gains[5]==rows$losses[5],arm_hits[5]==baseline_hits[5])

lf <- funnel[funnel$subset=='official' & funnel$band=='low',]
stopifnot(nrow(lf)==1)
initial <- lf$base_missing
group_size <- c(lf$absent_from_all_source_top5,lf$in_any_source_top5)
recovered <- c(lf$final_rescued_outside_source_top5,lf$final_rescued_inside_source_top5)
still_missing <- group_size-recovered
lost <- lf$lost_at_fusion+lf$lost_at_consensus
initial_hits <- metric('anchor')$top5_low
final_hits <- metric('consensus_protected')$top5_low
stopifnot(sum(group_size)==initial,initial_hits+initial==lf$n,
          all(still_missing>=0),still_missing[2]==lf$in_source_top5_but_still_missed,
          initial_hits+sum(recovered)-lost==final_hits)


W <- 504; H <- 315
black <- '#132F49'; white <- '#FFFFFF'; grey <- '#4B5D68'; gridcol <- '#D5E0E9'
blue <- '#235688'; orange <- '#AB4521'; green <- '#006E68'
pale <- '#D8E5EE'
X <- function(v) unit(v,'bigpts')
Y <- function(v) X(H-v)
drawtext <- function(x,y,s,n=8,col=black,b=FALSE,just='centre',rot=0) {
  grid.text(s,X(x),Y(y),rot=rot,just=c(just,'centre'),
    gp=gpar(fontsize=n,fontfamily='Arial',lineheight=1.03,col=col,fontface=if(b) 'bold' else 'plain'))
}
ln <- function(x,y,col=grey,lw=.75,lt=1) {
 grid.lines(X(x),Y(y),gp=gpar(col=col,lwd=lw,lty=lt,lineend='butt'))
}
boxfill <- function(x,y,w,h,fill,edge=NA,lw=.7) {
 grid.rect(X(x),Y(y),X(w),X(h),just=c('left','top'),gp=gpar(fill=fill,col=edge,lwd=lw))
}
dot <- function(x,y,col,r=3.1) grid.circle(X(x),Y(y),X(r),gp=gpar(fill=col,col=white,lwd=.95))
hatch <- function(x,b,w,h,fill,stroke=white,dist=4) {
 boxfill(x,b-h,w,h,fill)
 for(k in seq(dist/2,w+h,by=dist)){
  xx <- c(max(0,k-h),min(w,k))
  ln(x+xx,b-k+xx,stroke,.72)
 }
}
header <- function(x,i,s) {
 drawtext(x,7,i,11,'black',TRUE,'left')
 drawtext(x+12,7,s,9.4,black,TRUE,'left')
}
bracket <- function(x1,x2,y,s) {
 ln(c(x1,x1,x2,x2),y+c(2,0,0,2),grey,.76)
 drawtext(mean(c(x1,x2)),y-5.6,s,7.8,black,TRUE)
}
axisbox <- function(x1,x2,y1,y2,ticks,fun,label,xlab) {
 for(t in ticks) {
   ln(c(x1,x2),rep(fun(t),2),gridcol,.74,2)
   ln(c(x1-2.5,x1),rep(fun(t),2),grey)
   drawtext(x1-4.4,fun(t),as.character(t),7.5,grey,just='right')
 }
 ln(c(x1,x1,x2),c(y1,y2,y2),black,.87)
 drawtext(xlab,mean(c(y1,y2)),label,7.9,black,rot=90)
}
signed <- function(v) ifelse(abs(v)<.005,'0.00',sprintf('%+.2f',v))
fmt <- function(v)formatC(v,format='d',big.mark=',')

bands <- c('all','high','mid','low')
comp <- lapply(bands,function(v) do.call(rbind,lapply(arms[1:3],function(a){
 z<-subset(paired,subset=='official'&band==v&k==5&arm==a&baseline=='anchor')
 stopifnot(nrow(z)==1, z$net==z$gains-z$losses, abs(100*z$net/z$n-z$delta_pp)<1e-8)
 z
})))
stopifnot(all(Reduce('+',lapply(comp[2:4],function(r) r$net))==comp[[1]]$net))
xs <- c(32,153,274,395); wid <- 105
base <- '#798FA2'; loss <- '#AB4521'; top <- '#235688'; gain <- '#006E68'
frame <- function(x,y,w,h,t,lim,label=TRUE) {
 f <- function(val) y+h-h*(val-lim[1])/diff(lim)
 for(v in t){
   ln(c(x,x+w),rep(f(v),2),gridcol,.7,2)
   ln(x+c(-2,0),rep(f(v),2),grey)
   if(label)drawtext(x-3.5,f(v),as.character(v),7.2,black,FALSE,'right')
 }
 boxfill(x,y,w,h,NA,'#859EB1',.76)
 f
}
bar <- function(x,y1,y2,c)if(y1!=y2)boxfill(x-5.5,min(y1,y2),11,abs(y2-y1),c)
whisk <- function(x,y,v,c){
 yy <- y(c(v$ci_low_pp,v$ci_high_pp))
 ln(rep(x,2),yy,c,1)
 for(at in yy)ln(x+c(-2.65,2.65),rep(at,2),c,.95)
 boxfill(x-2.15,y(v$delta_pp)-2.15,4.3,4.3,c)
}
panelA <- function(){
 header(2,'a','Frozen BGE by label frequency')
 ln(c(222,236),c(7,7),grey,.94,2);drawtext(239,7,'Direct BGE',7.6,black,FALSE,'left')
 boxfill(284,4.5,5,5,top);drawtext(293,7,'Change (95% CI)',7.6,black,FALSE,'left')
 drawtext(6,63,'Top-5 change (pp)',8,black,FALSE,'centre',90)
 drawtext(6,138,'Records',8,black,FALSE,'centre',90)
 for(i in 1:4){
  x<-xs[i]; z<-comp[[i]]; xx<-x+c(18,52.5,87)
  drawtext(x+wid/2,22,sprintf('%s (n = %s)',c('Overall','High','Middle','Low')[i],fmt(z$n[1])),8.4,black,TRUE)
  tk<-list(c(-1,0,1,2),c(-1,0,1,2),seq(0,8,2),seq(-5,10,5))[[i]]
  y<-frame(x,30,wid,67,tk,list(c(-1,2.8),c(-1,2.8),c(-1,11),c(-7,13))[[i]])
  ln(c(x,x+wid),rep(y(0),2),grey,.98,2)
  for(j in 1:3) {
    whisk(xx[j],y,z[j,],top)
    drawtext(xx[j],35.9,signed(z$delta_pp[j]),7.6,top,TRUE)
  }
  tk<-list(seq(0,100,25),seq(0,60,20),seq(0,40,10),0:4)[[i]]
  y<-frame(x,108,wid,58,tk,c(0,c(123,77,46,5)[i]))
  for(j in 1:3){
    bar(xx[j]-5.5,y(0),y(z$gains[j]),gain)
    if(z$losses[j]>0)hatch(xx[j],y(0),11,y(0)-y(z$losses[j]),loss)
    drawtext(xx[j]-6,y(z$gains[j])-4.55,z$gains[j],7.25,gain,TRUE)
    drawtext(xx[j]+6,y(z$losses[j])-4.55,z$losses[j],7.25,loss,TRUE)
    drawtext(xx[j],178,c('Frequency\nonly','Ordinary\nfusion','Adjusted\nfusion')[j],7.3)
  }
 }
 boxfill(375,4,7,6,gain); drawtext(386,7,'Recovered',7.65,black,FALSE,'left')
 hatch(439,10,7,6,loss,dist=3.4);drawtext(450,7,'Displaced',7.65,black,FALSE,'left')
}
panelDepth<-function(){
 headerY <- 206
 drawtext(2,206,'b',11,black,TRUE,'left')
 drawtext(15,206,'SVC revision by starting list',8.7,black,TRUE,'left')
 z<-read_data('scope.csv')
 y<-frame(31,216,139,73,c(-3,-2,-1,0,1),c(-3.12,1.65))
 drawtext(6,252,'Top-5 change (pp)',8,black,FALSE,'centre',90)
 boxfill(115.9,216.6,53.5,71.8,"#FBF0E8")
 ln(c(31,170),rep(y(0),2),grey,.85,2)

 for(i in 1:2){
  m<-z[z$method==c("hist_svc","bge_svc")[i],]
  stopifnot(nrow(m)==5,all(m$hits-m$baseline==m$g-m$d),all(m$n==5486),all(m$unchanged_first==5486))
  cc<-c(blue,gain)[i]
  x<-seq(39,162,length.out=5)
  ln(x,y(m$pp),cc,1.4,i)
  for(j in 2:5){
   xx<-x[j]; bds<-y(c(m$lo[j],m$hi[j]))
   ln(c(xx,xx),bds,cc,1)
   for(bd in bds)ln(xx+c(-2.6,2.6),rep(bd,2),cc,.95)
  }
  for(j in 1:5)if(i==1)dot(x[j],y(m$pp[j]),cc,2.7) else if(j>1)boxfill(x[j]-2.2,y(m$pp[j])-2.2,4.4,4.4,cc)
  yl<-221+13*(i-1)
  ln(c(178,193),rep(yl,2),cc,1.4,i)
  if(i==1)dot(185.5,yl,cc,2.6) else boxfill(183.3,yl-2.2,4.4,4.4,cc)
  drawtext(197,yl,c('Archived','Frozen BGE')[i],7.5,black,TRUE,'left')
 }
 for(j in 1:5)drawtext(x[j],295,j-1,7.4)
 drawtext(100,306,'Maximum edits per list',7.6)
 boxfill(175,276,73,20,'#FBF0E8')
 for(j in 1:4){
  row<-z[z$method=="step" & z$cap==j,]
  drawtext(181,251+10*j,j,7.4)
  drawtext(210,251+10*j,paste0('+',row$g),7.6,gain,TRUE)
  drawtext(239,251+10*j,paste0('-',row$d),7.6,loss,TRUE)
 }
 drawtext(181,250,'Step',7.2,grey,TRUE)
 drawtext(210,250,'In',7.2,grey,TRUE)
 drawtext(239,250,'Out',7.2,grey,TRUE)
 ln(c(175,248),c(255,255),gridcol)
 drawtext(212,304,'Archived list',7.4,blue,TRUE)
}
panelB <- function() {
 drawtext(263,206,'c',11,'black',TRUE,'left');drawtext(275,206,'Low-frequency labels in frozen BGE',8.7,black,TRUE,'left')
 drawtext(333,216,'Source lists (30 misses)',7.9,black,TRUE)
 drawtext(451,216,'Top-5 hits (n = 89)',7.9,black,TRUE)
 y<-frame(289,224,92,60,c(0,25,50,75,100),c(0,100))
 for(i in 1:2){
  x<-c(312,358)[i]; pct<-100*recovered[i]/group_size[i]
  boxfill(x-15,224,30,y(pct)-224,pale)
  boxfill(x-15,y(pct),30,284-y(pct),gain)
  drawtext(x,mean(c(224,y(pct))),paste0(still_missing[i],'\nmissed'),7.4,blue,TRUE)
  drawtext(x,292,c('Absent','Present')[i],7.5)
  drawtext(x,303.5,sprintf('%d/%d (%0.1f%%)',recovered[i],group_size[i],pct),7.25,gain,TRUE)
 }
 drawtext(264,254,'Share (%)',7.5,black,FALSE,'centre',90)
 y<-frame(404,224,96,60,seq(56,64,2),c(56,65))
 
 counts<-c(initial_hits,initial_hits+sum(recovered),final_hits)
 for(i in 1:4){
  x<-c(417,440,463,486)[i]
  if(i%in%c(1,4)){
   count<-if(i==1) initial_hits else final_hits
   ln(x+c(-7,7),rep(y(count),2),top,1.8)
   dot(x,y(count),top,3);drawtext(x,y(count)-7,count,8,top,TRUE)
  } else if(i==2) {
   boxfill(x-6.5,y(counts[2]),13,y(counts[1])-y(counts[2]),gain)
   drawtext(x,mean(y(counts[1:2])),paste0('+',sum(recovered)),8,white,TRUE)
  } else {
   hatch(x-6.5,y(counts[3]),13,y(counts[3])-y(counts[2]),loss)
   drawtext(x,y(counts[2])-5.4,paste0('-',lost),8,loss,TRUE)
  }
  if(i<4)ln(c(x+6.5,x+16.5),rep(y(counts[i]),2),grey,.92,2)
  drawtext(x,292,c('Start','Gain','Loss','End')[i],7.3)
 }
 drawtext(452,303.5,sprintf('%+d net hits',final_hits-initial_hits),7.8,top,TRUE)
}

name="fig3_bge"
homeDir=home
H=314
dims=c(W,H)
panels=list(a=c(0,0,W,189),b=c(0,198,255,116),c=c(259,198,245,116))
paint=list(panelA,panelDepth,panelB)
separators=function(){ln(c(2,502),c(193,193),gridcol,.9);ln(c(256,256),c(200,311),gridcol,.9)}
source(file.path(dirname(homeDir),"render.R"),local=TRUE,encoding="UTF-8")
