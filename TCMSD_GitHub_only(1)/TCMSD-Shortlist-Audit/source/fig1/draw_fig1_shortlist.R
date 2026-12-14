#!/usr/bin/env Rscript
# Rscript --vanilla draw_fig1_shortlist.R [output_directory]
# Everything is generated with grid primitives. No external images or data needed.
library(grid)
args <- commandArgs(trailingOnly=TRUE)
script <- sub("^--file=", "", grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
out <- if(length(args)) args[1] else if(!is.na(script)) dirname(normalizePath(script)) else getwd()
dir.create(out,recursive=TRUE,showWarnings=FALSE)
# Example from the frozen CBMS figure source. Each row is AFTER temperature scaling.
# The unnamed 141 candidates share the remaining probability uniformly within row.
Tj <- c(1.20,.20,.85)
wj <- c(.40,.45,.15)
shown <- c("A","B","C","D","E","G","F")
p <- rbind(c(.30,.15,.13,.11,.10,.08,.07),
           c(.18,.13,.10,.09,.06,.04,.26),
           c(.22,.14,.12,.09,.05,.04,.20))
p <- cbind(p,matrix((1-rowSums(p))/141,3,141))
colnames(p) <- c(shown,paste0("other",1:141))
rownames(p) <- c("ZY-BERT","Character SVC","Character SGD")
stopifnot(ncol(p)==148, max(abs(rowSums(p)-1))<1e-10, sum(wj)==1)
pooled <- setNames(as.numeric(wj %*% p),colnames(p))
# Lambda = 0 for all ZY-BERT runs. No class penalty for this example.
s <- log(pmax(pooled,1e-15))
direct <- colnames(p)[order(p[1,],decreasing=TRUE)]
fused <- c(direct[1],head(setdiff(names(sort(s,decreasing=TRUE)),direct[1]),4))
stopifnot(identical(head(direct,5),LETTERS[1:5]),direct[7]=="F",
  which.max(p[2,])==7,identical(fused,c("A","F","B","C","D")),abs(pooled["F"]-.175)<1e-9)
write.csv(data.frame(label=colnames(p),t(p),pooled=pooled,score=s,direct=match(colnames(p),direct),
                     fused_top5=match(colnames(p),fused)),file.path(out,"synthetic_scores.csv"),row.names=FALSE,na="")
W <- 504; H <- 310
u <- function(x) unit(x,"bigpts")
v <- function(y) u(H-y)
white <- "#FFFFFF"; ink <- "#132F49"; muted <- "#495B6B"; edge <- "#A0B1C0"
blue <- "#235688"; pale <- "#E7F1FA"; teal <- "#006E68"; red <- "#AB4521"
mint <- "#DBF3EC"; peach <- "#FCE5D9"; rose <- "#F9CAC3"; grey <- "#EFF1F3"
txt <- function(x,y,s,z=8,co=ink,b=FALSE,j="centre"){
  grid.text(s,u(x),v(y),just=c(j,"center"),gp=gpar(fontfamily="Arial",fontsize=z,
                                         col=co,lineheight=.99,fontface=if(b) 2 else 1))}
box <- function(x,y,w,h,fc,ec=NA,lw=.85,r=0,lt=1){
  gp <- gpar(fill=fc,col=ec,lwd=lw,lty=lt)
  if(r>0) grid.roundrect(u(x+w/2),v(y+h/2),u(w),u(h),r=u(r),gp=gp)
  else grid.rect(u(x+w/2),v(y+h/2),u(w),u(h),gp=gp)}
arr <- function(k=3) grid::arrow(type="closed",length=u(k),angle=24)
ln <- function(x,y,c=muted,a=FALSE,lw=.9,lt=1){
 grid.lines(u(x),v(y),arrow=if(a) arr() else NULL,
    gp=gpar(col=c,fill=c,lwd=lw,lty=lt,lineend="round",linejoin="round"))}
arc <- function(x1,y1,x2,y2,c=muted,a=TRUE,lw=.85,vert=FALSE,lt=1){
  t <- seq(0,1,length.out=41); f <- 3*t^2-2*t^3
  ln(x1+(x2-x1)*(if(vert)f else t),y1+(y2-y1)*(if(vert)t else f),c,a,lw,lt)}
disc <- function(x,y,r,fc,ec=NA,lw=.9){
 grid.circle(u(x),v(y),r=u(r),gp=gpar(fill=fc,col=ec,lwd=lw))}
poly <- function(x,y,c) grid.polygon(u(x),v(y),gp=gpar(fill=c,col=NA))
lock <- function(x,y,c=white) {
 a <- seq(pi,0,length.out=25)
 ln(x+2*cos(a),y-.7-2.7*sin(a),c,lw=1.25)
 box(x-3.1,y-.7,6.2,4.75,c,r=.75)
 disc(x,y+1.0,.7,blue)
 ln(c(x,x),c(y+1.0,y+2.6),blue,lw=.8)}
fmt <- function(x,d=2) sub("^0","",sprintf(paste0("%.",d,"f"),x))
doc <- function(x,y){
 for(i in 2:0)box(x+i*2.6,y-i*2.6,18,23,white,"#487D68",.9,.5)
 box(x+3,y+3,8,2,"#487D68")
 for(j in 0:3)ln(c(x+3,x+15-3*(j==3)),rep(y+9+j*3,2),"#487D68",lw=.95)}
# Two large panels. The first shows the selected ZY-BERT policy.
# The second contrasts the main edit with a separately optional pass.

panel_a <- function(){
 txt(2,7,"a",11,ink,TRUE,"left")
 txt(17,7,"How a label outside the first five enters the list",9,ink,TRUE,"left")
 txt(499,7,"Synthetic ZY-BERT example",7.9,muted,FALSE,"right")
 for(k in 1:3){
  y<-39+25*(k-1)
  arc(76,64,94,y,muted)
  box(95,y-10,75,20,"#E8F1FA",r=2)
  txt(132.5,y-4,c("ZY-BERT","Char. SVC","Char. SGD")[k],8,ink,TRUE)
  txt(132.5,y+4.5,sprintf("T = %.2f",Tj[k]),7.6,muted)
  ln(c(171,180),rep(y,2),muted,TRUE)
 }
 box(4,41,72,46,"#E7F1F9",r=3)
 txt(40,51,"Chief complaint",8,ink,TRUE)
 ln(c(12,68),rep(60,2),edge)
 txt(40,73,"History of\npresent illness",7.8,ink,TRUE)
 txt(40,99,"Two text fields",7.6,muted)
 for(j in 1:7){
  x<-194+26*(j-1)
  txt(x,21,shown[j],8,if(j==7)teal else ink,TRUE)
  for(k in 1:3){
   y<-39+25*(k-1);v<-p[k,j]
   fill<-colorRampPalette(c("#EFF5FA","#97BDD9","#164674"))(31)[1+round(v*100)]
   box(x-12.5,y-10,25,20,fill)
   txt(x,y,fmt(v),8,if(v>.22)white else ink,j==7)
  }
  txt(x,111,sprintf("%.4f",pooled[j]),7.35,if(j==7)teal else ink,TRUE)
 }
 box(337,28,26,72,NA,teal,1.6)
 txt(166,111,"Pooled",7.7,ink,TRUE,"right")
 txt(434,21,"Contribution to F",8.1,ink,TRUE)
 for(k in 1:3){
  y<-39+25*(k-1)
  v<-wj[k]*p[k,"F"]
  box(404,y-5,50,10,"#E4F2EF")
  box(404,y-5,50*v/.12,10,teal)
  txt(402,y,sprintf("w=%.2f",wj[k]),7.55,ink,FALSE,"right")
  txt(461,y,sprintf("%.3f",v),8,teal,TRUE,"left")
 }
 box(380,102,115,18,teal,r=2)
 txt(437.5,111,"F   0.175   /   rank 7 → 2",8,white,TRUE)
 txt(4,128,"Seven of 148 labels shown in direct rank order. Each row gives temperature-scaled probabilities.",7.6,muted,FALSE,"left")
 txt(498,128,"λ = 0",7.7,ink,FALSE,"right")
}
panel_b <- function(){
 ln(c(3,501),c(139,139),"#BDCBD6",lw=.8)
 txt(2,147,"b",11,"black",TRUE,"left")
 txt(18,147,"One exchange, two possible outcomes",8.5,ink,TRUE,"left")
 fills <- c("#E8F1FA","#EBF6F4","#F1F4F7")
 rr <- function(x,y,w,s,co=ink) {
   box(x-w/2,y-8,w,16,white,co,.83,8)
   txt(x,y,s,7.65,co)}
 strip <- function(x,y,s) {
   for(k in 1:5){
     i <- s[k]
     col <- switch(i,'A'=blue,'F'=teal,'E'=red,ink)
     box(x+(k-1)*15,y-7,14,14,switch(i,'A'=blue,'F'=mint,'E'=peach,white),col,.8,1.6)
     txt(x+7+(k-1)*15,y,i,8.2,if(i=="A")white else col,TRUE)
   }}
 # Three stages.
 pushViewport(viewport(x=unit(.5,"npc")+u(16)))
 yc <- c(180,238,289)
 for(i in 1:3) {
   y <- yc[i]
   xl <- 126
   yh <- c(155,214,272)[i]; yl <- c(206,264,306)[i]
   poly(c(52,xl,461,461,xl,52),c(y-4,yh,yh,yl,yl,y+4),fills[i])
   disc(47,y,18.5,white,ink,1.2)
   txt(47,y,c("Fusion","Paired\nscoring","Optional\nswap")[i],7.7,ink,TRUE)
   if(i==1) ln(c(47,47),c(y+19,yc[i+1]-20),ink,TRUE,1.15,if(i==1)1 else 2)
   if(i<3) ln(c(107,454),rep(yl+4,2),muted,FALSE,.75,3)
   txt(116,y,c("Rerank\nseats 2–5","Reference\nlabel","High-frequency\nproposal")[i],7.65,ink,FALSE,"left")
 }
 ln(c(28,11,11,26),c(180,180,289,289),ink,TRUE,.9,2)
 txt(225,164,"Direct Top-5",8,ink,TRUE)
 strip(188,180,head(direct,5))
 ln(c(264,279),rep(180,2),ink,TRUE)
 rr(312,180,62,"F in, E out")
 ln(c(344,359),rep(180,2),ink,TRUE)
 txt(397,164,"Fused Top-5",8,ink,TRUE)
 strip(360,180,fused)
 lock(194,196,blue)
 txt(202,196,"Protected",7.4,blue,TRUE,"left")
 for(j in 1:2) {
   y <- c(227,251)[j]; col <- c(teal,red)[j]
   txt(207,y,c("F","E")[j],7.65,ink,TRUE,"left")
   ln(c(217,244),rep(y,2),ink,TRUE)
   rr(271,y,52,c("Miss","Hit")[j])
   ln(c(298,311),rep(y,2),ink,TRUE)
   rr(338,y,52,c("Hit","Miss")[j],col)
   ln(c(365,384),rep(y,2),ink,TRUE)
   txt(389,y,c("Recovery","Displacement")[j],8,col,TRUE,"left")
 }
 rr(243,289,86,"Rank and margin")
 ln(c(286,305),rep(289,2),ink,TRUE,.85,2)
 rr(367,289,122,"At most one swap in ranks 2\u20135")
 popViewport()
}

name="fig1_shortlist"
homeDir=out
dims=c(W,H)
panels=list(a=c(0,0,W,137),b=c(0,138,W,172))
paint=list(panel_a,panel_b)
source(file.path(dirname(homeDir),"render.R"),local=TRUE,encoding="UTF-8")
