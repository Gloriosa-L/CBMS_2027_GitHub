# TCM-SD standalone study schematics. Run Rscript --vanilla draw_schematic.R
library(grid)
arg <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- if(is.na(arg)) getwd() else dirname(normalizePath(arg,winslash="/"))
read <- function(n) read.csv(file.path(root,"data",n))
D <- read("edits.csv"); T0 <- read("summary.csv"); R <- read("rank_counts.csv")
stopifnot(nrow(D)==30, nrow(T0)==6,nrow(R)==12)
seeds <- c(6791,829,2027)
# Explicit indexing keeps arguments out of the data-frame evaluation space.
counts <- function(e,s,a) as.numeric(R[R$encoder==e & R$seed==s & R$arm==a,4:8])
models <- c("ZY-BERT","MacBERT")
enc <- c("zybert","macbert")
for(i in 1:2) for(j in 1:3){
 z <- D[D$encoder==enc[i]&D$seed==seeds[j],]
 h <- T0[T0$model==models[i]&T0$seed==seeds[j],]
 a <- counts(enc[i],seeds[j],"direct")
 b <- counts(enc[i],seeds[j],"with_rear_policy")
 stopifnot(sum(z$records)==5486,identical(z$replacements,0:4),sum(a)==sum(z$kept+z$displaced),
    sum(b)==sum(z$kept+z$recovered),a[1]==b[1],sum(b-a)==h$net,h$one_net==z$net[2],
    h$multi_net==sum(z$net[3:5]),abs(h$gains_pct-100*h$multi_net/h$net)<1e-7)
}
T0 <- T0[order(match(T0$model,models),match(T0$seed,seeds)),]
out <- root
ink <- "#132F49";slate <- "#4D647A";pink <- "#E0EFF8";deg <- "#E9F0F5";blue <- "#C6D9FA"
black <- "#314C63";white <- "white";g <- "#98ABBC"
X <- function(u)unit((u-ox)*.8,"bigpts")
Y <- function(u)unit((oy+H-u)*.8,"bigpts")
L <- function(u)unit(u*.8,"bigpts")
txt <- function(x,y,s,n=11,col=ink,b=FALSE,adj="centre"){
 grid.text(s,X(x),Y(y),just=c(adj,"centre"),gp=gpar(fontfamily="Arial",fontface=if(b)"bold" else "plain",fontsize=max(n,11.6)*.8,col=col,lineheight=1.03))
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
ranklist <- function(x,y,title,v){
 rect(x,y,77,90,white,black,0,1.0)
 rect(x+.7,y+.7,75.6,19,if(title=="Direct")"#DFEBF5" else "#D6F0E9")
 txt(x+38.5,y+11,title,10.7,black,TRUE)
 line(c(x+7,x+70),rep(y+20,2),g,.75)
 for(k in 1:5){
  yy <- y+28+12.5*(k-1)
  txt(x+8,yy,paste0("#",k),9.6,black,FALSE,"left")
  line(c(x+25,x+36),rep(yy,2),"#ADBDC9",.9)
  txt(x+68,yy,num(v[k]),10.2,black,k==1,"right")
 }
}
top <- function(){
 # Top feedback-shaped connector carries selected parameters only.
 line(c(496,269,269),c(73,73,106),slate,1.4,1,TRUE)
 line(c(605,707,707),c(73,73,105),slate,1.4,1,TRUE)
 rect(430,56,244,35,deg,r=5)
 txt(550.5,73.5,"Settings fixed on development data",11.8)
 txt(107,73,"Score the record",14,ink,TRUE,"left")
 rect(108,108,317,142,"#ECF4FB","#89A9C6",0,1.0,"13")
 xx <- c(156,269,390)
 for(i in 1:3)txt(xx[i],123,c("Encoder","Score fusion","SVC + SGD")[i],11)
 chip(156,145,10,ink,pink);mix(269,145);bars(390,145)
 arr(183,145,244,145);arr(362,145,294,145)
 arr(156,185,156,165);arr(390,185,390,165);arr(269,164,269,184)
 page(156,204,9.6,ink,pink);slates(269,204);matrixicon(390,204)
 txt(156,231,"Complaint\n+ history",10.7);txt(269,231,"Ranked\nsyndromes",10.7);txt(390,231,"Character\nTF-IDF",10.7)
 txt(328,175,"148 labels",10.5,slate)
 line(c(269,269,478),c(250,284,284),slate,1.4,1,TRUE)
 rect(489,101,125,208,NA,"#9BB1C2",0,1.0,"13")
 for(i in 1:5){
  y <- 108+(i-1)*40
  rect(497,y,109,34,deg,r=4.7)
  txt(551.5,y+17,c("First prediction","Channel ranks","Class counts","Exchange rule","Fused ranking")[i],11.2)
 }
 arr(625,202,658,202);rect(669,106,76,193,"#1C476E",r=8)
 for(k in 1:5){
  y<-173+22*(k-1)
  rect(679,y,56,16,if(k==1)"#B9E4DB" else "#EDF5FB",r=2)
  txt(707,y+8,if(k==1)"1 fixed" else paste("Rank",k),11.7,ink,k==1)
 }
 txt(707,138,"Five-label\nshortlist",11.5,white,TRUE)
 arr(756,202,789,202)
 for(i in 1:3){
  y <- c(108,184,260)[i]
  rect(799,y,81,38,deg,r=4.3)
  txt(839.5,y+19,c("Keep the\nfirst label","Fill ranks\n2 to 5","Optional\nexchange")[i],11)
  if(i<3)arr(839.5,y+47,839.5,y+67)
 }
 txt(267,324,"Two-field syndrome scoring",11.5,ink,TRUE)
 txt(551.5,324,"Policy inputs",11.5,ink,TRUE)
 txt(707,324,"List budget",11.5,ink,TRUE)
 txt(839,324,"Inference",11.5,ink,TRUE)
}
fine <- "#2774AD";teal <- "#006B61";purple <- "#55588A"
subsetD <- function(i=1) D[D$encoder==enc[i]&D$seed==6791,]
bottom <- function(){
 line(c(106,878),rep(353,2),slate,1.05,"54")
 txt(112,376,"Rank of the reference label",14,ink,TRUE,"left")
 txt(112,399,"Fine-tuned encoders   /   5,486 records   /   Seed 6791",11.6,slate,FALSE,"left")
 for(i in 1:2){
  y <- c(470,586)[i];cc <- c("#235688","#6A5499")[i]
  circ(145,y-8,24,c("#D9E9FA","#EAE2F3")[i],cc);circ(145,y-8,19,white,cc)
  chip(145,y-8,12,cc)
  txt(145,y+32,models[i],11,ink,TRUE)
  arr(179,y,200,y)
  ranklist(210,y-45,"Direct",counts(enc[i],6791,"direct"))
  arr(297,y,353,y)
  ranklist(363,y-45,"Revised",counts(enc[i],6791,"with_rear_policy"))
  rect(453,y-45,102,90,"#F2F5F8",r=4)
  z <- subsetD(i)
  for(j in 1:3){
   yy <- y-28+(j-1)*28
   rect(457,yy-11,94,22,c("#D9F0E8","#FBE6DE","#DCE9F4")[j],r=2)
   txt(462,yy,c("Recovered","Displaced","Net")[j],10.3,ink,FALSE,"left")
   txt(546,yy,c(sum(z$recovered),sum(z$displaced),paste0("+",sum(z$net)))[j],11.1,c("#00695E","#A53E19","#235688")[j],TRUE,"right")
  }
 }
 review()
 limits <- function(x) sprintf("%.1f–%.1f%%",min(x),max(x))
 rect(106,642,773,39,"#E4F3F0",r=5)
 txt(492,661.5,paste("Fine-tuned models, 2–4 edits    ·   ",limits(T0$edits_pct),"of edited lists    ·   ",limits(T0$gains_pct),"of net additional hits"),12.3,teal,TRUE)
}

ox <- 86;oy <- 34;H <- 665;W <- 810

review <- function(){
 z<-read.csv(file.path(root,"data","review.csv"),fileEncoding="UTF-8-BOM",check.names=FALSE)
 z<-z[match(paste0("置换第",1:4,"步"),z[,1]),]
 v<-as.matrix(z[,4:7]); stopifnot(all(rowSums(v)==z[,2]),all(colSums(v)==c(86,16,4,53)),all(colSums(v[3:4,])==c(26,1,0,16)))
 line(c(570,570),c(370,627),"#B6CBD8",1)
 txt(582,376,"Physician review of displacements",13.5,ink,TRUE,"left")
 txt(582,399,"Stronger text support   /   159 archived SVC pairs",11.6,slate,FALSE,"left")
 cols<-c("#304D78","#B35126","#CCB06B","#CBD6DF")
 for(k in 1:4){
  xx<-c(584,675,747,791)[k]
  rect(xx,417,9,9,cols[k])
  txt(xx+13,421,c("Removed","Added","Tie","Unclear")[k],11.6,ink,FALSE,"left")
 }
 for(i in 1:4) {
  y<-452+32*(i-1)
  txt(583,y,paste("Step",i),11.9,ink,TRUE,"left")
  xx<-635
  for(k in 1:4){
   l<-v[i,k]*2.93
   if(l>0)rect(xx,y-9,l,18,cols[k],white,0,.6)
   if(l>14)txt(xx+l/2,y,v[i,k],11.6,if(k<=2)white else ink,TRUE)
   if(l>0 && l<=14){
    xx2<-635+z[i,2]*2.93
    text0<-paste0(c("Removed ","Added ","Tie ","Unclear ")[k],v[i,k])
    line(c(xx+l/2,xx+l/2,xx2+9),c(y+5,y+11,y+11),ink,.88)
    txt(xx2+11,y+10,text0,11.6,ink,FALSE,"left")
   }
   xx<-xx+l
  }
  txt(877,y,paste0("n = ",z[i,2]),11.6,ink,FALSE,"right")
 }
 rect(583,570,297,56,"#EFF4F8",r=4)
 txt(731,585,"Steps 3–4   /   43 displacements, 0 recoveries",11.8,ink,TRUE)
 txt(731,609,"Removed 26      Added 1      Unclear 16",11.6,ink)
}

name="Schematic"
homeDir=root
dims=c(648,532)
panels=list(a=c(0,0,648,252),b=c(0,259,648,273))
paint=list(top,bottom)
source(file.path(dirname(homeDir),"render.R"),local=TRUE,encoding="UTF-8")
