# TCM-SD standalone study schematics. Run Rscript --vanilla draw_arch.R
library(grid)
arg <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- if(is.na(arg)) getwd() else dirname(normalizePath(arg,winslash="/"))
ink <- "#132F49";slate <- "#4D647A";pink <- "#FFD9D1";deg <- "#D0D0D0";blue <- "#C6D9FA"
black <- "#314C63";white <- "white";g <- "#71767C"
X <- function(u)unit((u-ox)*.8,"bigpts")
Y <- function(u)unit((oy+H-u)*.8,"bigpts")
L <- function(u)unit(u*.8,"bigpts")
txt <- function(x,y,s,n=11,col=ink,b=FALSE,adj="centre"){
 grid.text(s,X(x),Y(y),just=c(adj,"centre"),gp=gpar(fontfamily="Arial",fontface=if(b)"bold" else "plain",fontsize=n*.8,col=col,lineheight=1.03))
}
rect <- function(x,y,w,h,fill=white,edge=NA,r=0,lw=1,lt=1){
 p <- gpar(fill=fill,col=edge,lwd=lw,lty=lt)
 if(r>0)grid.roundrect(X(x+w/2),Y(y+h/2),L(w),L(h),r=L(r),gp=p) else
 grid.rect(X(x+w/2),Y(y+h/2),L(w),L(h),gp=p)
}
line <- function(x,y,col=ink,lw=1.12,lt=1,ar=FALSE){
 grid.lines(X(x),Y(y),gp=gpar(col=col,lwd=lw,lty=lt,lineend="round",linejoin="round",fill=col),
            arrow=if(ar)grid::arrow(length=L(5.7),type="closed",angle=22) else NULL)
}
arr <- function(x1,y1,x2,y2,col=slate,lw=1.22) line(c(x1,x2),c(y1,y2),col,lw,1,TRUE)
circ <- function(x,y,r,fill=white,edge=NA,lw=1)grid.circle(X(x),Y(y),L(r),gp=gpar(fill=fill,col=edge,lwd=lw))
poly <- function(x,y,fill,edge=NA,lw=1,lt=1)grid.polygon(X(x),Y(y),gp=gpar(fill=fill,col=edge,lwd=lw,lty=lt,linejoin="round"))
num <- function(v)format(v,big.mark=",",trim=TRUE,scientific=FALSE)
chip <- function(x,y,r=10,fg=ink,bg=white,solid=FALSE){
 a <- r*.78
 for(k in c(-.48,0,.48))for(j in c(-1,1)){
  line(x+j*c(.7,1)*r,rep(y+k*r,2),fg,1.35)
  line(rep(x+k*r,2),y+j*c(.7,1)*r,fg,1.35)
 }
 rect(x-a,y-a,2*a,2*a,if(solid)fg else bg,fg,r*.12,1.5)
 rect(x-a*.56,y-a*.56,1.12*a,1.12*a,NA,if(solid)bg else fg,r*.05,1.15)
}
page <- function(x,y,r=10,fg=ink,bg=white){
 poly(x+r*c(-.78,.23,.78,.78,-.78),y+r*c(-1,-1,-.48,1,1),bg,fg,1.32)
 line(x+r*c(.23,.23,.78),y+r*c(-1,-.48,-.48),fg,1.12)
 for(k in 0:2)line(x+r*c(-.48,if(k==2).14 else .47),rep(y+r*(-.17+k*.36),2),fg,1.1)
}
matrixicon <- function(x,y){
 for(i in 0:2)for(j in 0:2) rect(x-8.5+6*i,y-8.5+6*j,4.5,4.5,if((j+i)%%3==0) ink else NA,ink,.55,1)
}
mix <- function(x,y){
 for(j in -1:1){
  line(c(x-6,x+3),c(y+7*j,y),ink,1.3)
  circ(x-7,y+j*7,2.1,pink,ink,1.2)
 }
 circ(x+5.5,y,3.3,ink)
}
bars <- function(x,y){
 for(j in 0:3) rect(x-9+5*j,y+8-c(7,16,12,9)[j+1],3.25,c(7,16,12,9)[j+1],ink)
 line(x+c(-10,10),rep(y+9.5,2),ink,1.1)
}
slates <- function(x,y,fg=ink,bg=white,r=1){
 for(i in 0:4){
  yy <- y+(-8+i*4)*r
  rect(x-9*r,yy-1.25*r,2.48*r,2.48*r,fg)
  line(x+r*c(-4,9),rep(yy,2),fg,1.45*r)
 }
}
database <- function(x,y,r=1){
 for(j in 2:0){
  q <- seq(0,2*pi,length=61)
  rect(x-13*r,y+(j-1)*7*r,26*r,6*r,black)
  poly(x+13*r*cos(q),y+(j-1)*7*r+6*r+4*r*sin(q),black)
  poly(x+13*r*cos(q),y+(j-1)*7*r+4*r*sin(q),black,white,1.25)
 }
}
models <- c("ZY-BERT","MacBERT")

W <- 630;H <- 385;ox <- oy <- 0
navy <- "#235688"; sea <- "#006E68";sky <- "#EAF2FC";pale <- "#F2F5FA"
unitbox <- function(x,y,w,h,s,bg,br=ink,b=FALSE,sz=10){
 rect(x-w/2,y-h/2,w,h,bg,br,3,.96);txt(x,y,s,sz,ink,b)
}
plotA <- function(){

 txt(4,11,"a",15,black,TRUE,"left");txt(22,11,"Full fine-tuning",13.1,ink,TRUE,"left")


 # A single post-norm encoder with paired inputs. No decoder in this study.
 rect(5,98,153,151,"#F7FAFC",black,5,1.1)
 for(y in c(223,158)){
  if(y>200)unitbox(80,y,108,29,"Multi-head\nself-attention","#C6DFF2",black)
  if(y<200)unitbox(80,y,108,29,"Feed-forward\nGELU","#C6DFF2",black)
  unitbox(80,y-36,110,19,"Add & Norm","#E5EEF5",black,TRUE)
  arr(80,y-15,80,y-26,black,.98)
  line(c(80,15,15,24),y+c(20,20,-36,-36),black,1.1,1,TRUE)
 }
 
 arr(80,273,80,238,black,.97);arr(80,178,80,173,black,.97)
 
 arr(80,112,80,91,black,1)
 unitbox(80,77,140,27,"[CLS] projection + tanh\nDropout 0.10",sky,navy)
 arr(80,63,80,53,black,.96);unitbox(80,42,140,21,"Linear to 148 logits","#C9ECE3",black,TRUE)
 unitbox(80,289,141,31,"Token, position and\nsegment embeddings","#E3EEF8",black)
 arr(80,320,80,305,black,.96)
 rect(5,321,151,51,sky,navy,2)
 txt(80,334,"[CLS]  Complaint  [SEP]",10.1,navy,TRUE)
 txt(80,347,"History  [SEP]",10.1,navy,TRUE)
 txt(80,362,"Up to 128 tokens",9.8)
 line(c(158,171),rep(163,2),navy,1,"33")
 rect(171,30,134,223,white,navy,4,1,"44")
 txt(238,44,"Encoder dimensions",11,navy,TRUE)
 for(j in 1:2){
  y<-57+(j-1)*97
  rect(177,y,122,20,sky)
  txt(238,y+10,models[j],10.8,navy,TRUE)
  for(i in 1:4){
   txt(182,y+32+(i-1)*17,c("Blocks","Hidden size","Heads","FFN size")[i],10,ink,FALSE,"left")
   txt(292,y+32+(i-1)*17,c("24","1,024","16","4,096","12","768","12","3,072")[i+(j-1)*4],10,ink,TRUE,"right")
  }
 }

 rect(171,265,134,107,"#ECF4F9",r=5)
 txt(238,280,"All layers updated",10.6,navy,TRUE)
 for(i in 1:4){
  yy<-299+(i-1)*18
  txt(179,yy,c("Optimizer","Learning rate","Batch size","Epochs")[i],10,ink,FALSE,"left")
  txt(297,yy,c("AdamW","0.00002","8","3")[i],10,navy,TRUE,"right")
 }
}
plotB<-function(){
 txt(322,11,"b",15,black,TRUE,"left");txt(340,11,"Frozen BGE with a trainable head",13.1,ink,TRUE,"left")
 stage <- function(x,y,w,h,title){
  rect(x,y,w,h,"#F4F8FC","#81A0B9")
  rect(x,y,w,18,"#E1EDF6","#81A0B9")
  txt(x+w/2,y+9,title,10.35,ink,TRUE)
 }
 for(i in 1:2){
  x<-c(324,479)[i]
  stage(x,31,144,56,c("Chief complaint","History of present illness")[i])
  for(j in 2:0)page(x+23+3*j,65+2*j,10,navy,white)
  txt(x+91,68,c("32 tokens max.","128 tokens max.")[i],10.2)
  arr(x+72,87,x+72,101,black)
 }
 stage(324,102,299,91,"Shared frozen BGE")
 for(i in 1:2){
  x <- c(396,551)[i]
  rect(x-62,128,124,17,"#235688")
  txt(x,136.5,"Transformer encoder",10,white,TRUE)
  arr(x,145,x,154,black,.96)
  for(k in 0:11)rect(x-54+9*k,155,8,11,"#6894B5")
  txt(x,180,"512 dimensions",10.3,slate)
  arr(x,193,x,205,black)
 }
 rect(324,206,299,165,"#F0F8F6","#70A79F")
 rect(324,206,299,18,"#CCE8E1","#70A79F")
 txt(473.5,215,"Trainable head",10.35,sea,TRUE)
 txt(473,235,"Center   \u2192   L2 normalization   \u2192   \u00d718",10)
 for(i in 1:2){
  x<- c(397,550)[i]
  unitbox(x,263,137,31,"Linear 512 to 256\nLN, GELU, dropout 0.22","#DCF2ED",sea)
  line(c(x,x,473),c(279,287,287),ink,1.12)
 }
 circ(473,287,2,ink);arr(473,287,473,295,ink)
 unitbox(473,310,244,30,"Concatenate and project 512 to 320\nLN, GELU, dropout 0.28","#DCF2ED",sea)
 arr(473,326,473,334,ink)
 unitbox(473,343,143,17,"Linear to 148 logits","#C9ECE3","#006E68",TRUE)
 txt(473,362,"Smoothed cross-entropy + top-3 hard-negative penalty",9.8,ink)
}

name="fig4_architecture"
homeDir=root
dims=c(504,308)
panels=list(a=c(0,0,249,308),b=c(253,0,251,308))
paint=list(plotA,plotB)
separators=function()line(c(313,313),c(3,382),"#BCCFDA",.9)
source(file.path(dirname(homeDir),"render.R"),local=TRUE,encoding="UTF-8")
