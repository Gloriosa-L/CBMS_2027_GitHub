#!/usr/bin/env Rscript
# R >= 4.3, grDevices with Cairo support, base grid. Run from any directory.
library(grid)
scr <- sub("^--file=", "", grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
root <- if (is.na(scr)) getwd() else dirname(normalizePath(scr))
loadtable <- function(s) read.csv(file.path(root,"data",paste0(s,".csv")),fileEncoding="UTF-8-BOM")
m <- loadtable("formal_metrics")
p <- loadtable("formal_paired")
rk <- subset(loadtable("rank_counts"),seed==6791)
stopifnot(nrow(m)==4,nrow(p)==8,nrow(rk)==4,all(m$seed==6791),all(p$seed==6791),
          all(m$subset=="official"),all(p$subset=="official"),all(p$top1_gain==0 & p$top1_loss==0))
models <- c("ZY-BERT","MacBERT")
bands <- c("low","mid","high","all")
bn <- c("Low","Middle","High","Overall")
D <- lapply(1:2,function(i){
  a <- m[m$method==c("ZY_BERT_all_layers","MacBERT_direct")[i],]
  b <- m[m$method==c("ZY_BERT_repair","MacBERT_repair")[i],]
  h <- p[p$comparison==paste(b$method,"vs",a$method),]
  h <- h[match(bands,h$group),]
  cols <- c("low_top5","mid_top5","high_top5","top5")
  h$old <- as.numeric(a[1,cols])
  h$new <- as.numeric(b[1,cols])
  h$net <- h$top5_gain-h$top5_loss
  u <- rk[rk$encoder==c("zybert","macbert")[i],]
  ranks <- sapply(c("direct","with_rear_policy"),function(f)
    cumsum(as.numeric(u[u$arm==f,paste0("rank",1:5)])))
  stopifnot(identical(h$group,bands),all(h$new-h$old==h$net),all(h$top5_gain<=h$n-h$old),
    all(h$top5_loss<=h$old),all(h$n==c(89,512,4885,5486)),a$top1==b$top1,
    max(abs(100*h$net/h$n-h$top5_delta_pp))<1e-8,
    all(h$top5_ci_low<=h$top5_delta_pp & h$top5_ci_high>=h$top5_delta_pp),
    all(ranks[1,]==a$top1),all(ranks[5,]==c(a$top5,b$top5)),
    all(colSums(h[1:3,c("top5_gain","top5_loss","new","old")])==unlist(h[4,c("top5_gain","top5_loss","new","old")])))
  list(h=h,ranks=ranks)
})
W <- 504; H <- 361
black <- "#132F49"; muted <- "#455463"; guide <- "#B1BBC3"; blue <- "#235688"
rust <- "#AB4521"; teal <- "#006E68"; pale <- "#E9EDF0"
X <- function(x) unit(x/72,"inches")
Y <- function(y) X(H-y)
s <- function(x,y,t,z=7.6,b=F,col=black,j="centre"){
 grid.text(t,X(x),Y(y),just=c(j,"centre"),gp=gpar(fontfamily="Arial",fontsize=z,col=col,fontface=if(b)2 else 1))
}
ln <- function(x,y,co=guide,w=.75,l=1) grid.lines(X(x),Y(y),gp=gpar(col=co,lwd=w,lty=l,lineend="butt"))
box <- function(x,y,w,h,c) grid.rect(X(x),Y(y),X(w),X(h),just=c("left","top"),gp=gpar(fill=c,col=NA))
fm <- function(x) format(x,big.mark=",",trim=T)
poly <- function(x,y,c) grid.polygon(X(x),Y(y),gp=gpar(fill=c,col=NA))
forest <- function(){
 s(2,8,"a",11,T,black,"left")
 s(15,13,"Encoder, band (n)",8.4,T,black,"left")
 s(162,8,"Top-5 coverage change (pp)",8.2,T)
 s(162,19,"Revised minus direct",7.55,T)
 s(255,13,"Estimate [95% CI]",8.05,T)
 xx <- function(x) 125+1.96*x
 for(i in 1:2){
  d <- D[[i]]$h
  for(k in 1:4){
   y <- 31+((i-1)*4+k-1)*12
   r <- d[k,]
   if(k==4) box(3,y-6,293,12,"#E4EFF7") else if(k%%2==1) box(3,y-6,293,12,"#F3F7FA")
   s(6,y,paste(models[i],bn[k],sep=", "),7.65,k==4,black,"left")
   s(112,y,paste0("(",fm(r$n),")"),7.4,F,black,"right")
   ln(xx(c(r$top5_ci_low,r$top5_ci_high)),rep(y,2),"#426783",1.2)
   if(i==1)box(xx(r$top5_delta_pp)-1.72,y-1.72,3.44,3.44,blue) else grid.circle(X(xx(r$top5_delta_pp)),Y(y),X(1.85),gp=gpar(fill="#6A5499",col=NA))
   s(236,y,sprintf("%+.2f",r$top5_delta_pp),7.65,k==4,black,"right")
   s(239,y,sprintf("[%.2f, %.2f]",r$top5_ci_low,r$top5_ci_high),7.65,k==4,black,"left")
  }
 }
 ln(rep(xx(0),2),c(25,121),black,.85,2)
 ln(xx(c(-5,42)),c(121,121),muted)
 for(j in seq(0,40,10)){
  ln(rep(xx(j),2),c(121,124),muted); s(xx(j),129,j,7.45)
 }
}

bars <- function(){
 s(302,8,"b",11,T,black,"left")
 s(315,8,"Paired changes by frequency",8.65,T,black,"left")
 s(360,22,"Displaced",7.8,T,rust)
 s(447,22,"Recovered",7.8,T,teal)
 for(i in 1:2){
  v<-D[[i]]$h
  y<-33+(i-1)*57
  box(304,y-5.5,198,11,"#EFF4F8")
  s(307,y,models[i],7.9,T,black,"left")
  s(499,y,sprintf("%d − %d = %+d",v$top5_gain[4],v$top5_loss[4],v$net[4]),7.85,T,black,"right")
  for(k in 1:3){
   yy<-y+13*k
   s(308,yy,bn[k],7.6,F,muted,"left")
   g<-v$top5_gain[k];d<-v$top5_loss[k]
   box(390-d,yy-3.5,d,7,rust);box(390,yy-3.5,g,7,teal)
   s(386-d,yy,d,7.6,T,rust,"right");s(394+g,yy,g,7.6,T,teal,"left")
  }
  ln(rep(390,2),y+c(7,45),black,.85)
 }
}
marker <- function(x,y,k) {
 if(k==2) grid.circle(X(x),Y(y),X(2.25),gp=gpar(col="#006E68",fill="#8AD4C5",lwd=1.1))
 else grid.polygon(X(x+c(-2.45,0,2.45)),Y(y+c(-1.8,2.36,-1.8)),gp=gpar(col="#235688",fill="#A6C7E1",lwd=1.12))
}
curves <- function(i,x){
 if(i==1)s(2,156,"c",11,T,black,"left")
 s(x+42,156,models[i],8.6,T,black,"left")
 s(x+238,156,sprintf("Top-5    %.2f%% → %.2f%%",100*D[[i]]$ranks[5,1]/5486,100*D[[i]]$ranks[5,2]/5486),7.7,T,teal,"right")
 xx <- function(v) x+46+46*(v-1)
 yy <- function(v) 223-(v-70)*1.98
 grid.text("Coverage (%)",X(x+15),Y(193),rot=90,gp=gpar(fontfamily="Arial",fontsize=7.6))
 ln(x+c(34,34,241),c(163.6,223,223),"#555555")
 for(k in seq(70,100,10)){
  ln(x+c(31,34),rep(yy(k),2),muted);s(x+29,yy(k),k,7.25,F,black,"right")
 }
 for(k in 1:5) {
  ln(rep(xx(k),2),c(223,226),muted);s(xx(k),231,k,7.3)
 }
 s(x+138,241,"Top-k",7.6)
 for(j in 2:1){
  v <- yy(100*D[[i]]$ranks[,j]/5486);co <- c("#235688","#006E68")[j]
  ln(xx(1:5),v,co,1.55,if(j==1)2 else 1)
  for(k in 1:5){marker(xx(k),v[k],j);if(k==2)s(xx(k)+if(j==1)5 else -4,v[k]+if(j==1)9 else -8,sprintf("%.1f%%",100*D[[i]]$ranks[k,j]/5486),7.4,T,co)}
  y <- 216-(j-1)*11
  ln(x+c(183,199),rep(y,2),co,1.55,if(j==1)2 else 1);marker(x+191,y,j)
  s(x+202,y,c("Direct","Revised")[j],7.4,F,black,"left")
 }
}

paired <- function(x,i) {
 h<-D[[i]]$h[4,];g<-h$top5_gain;d<-h$top5_loss;hh<-h$old-d;mm<-h$n-h$old-g
 stopifnot(hh+mm+g+d==5486,hh+g==h$new)
 s(x+25,260,models[i],8.55,T,black,"left")
 s(x+240,260,sprintf("%s → %s hits    (%+d)",fm(h$old),fm(h$new),g-d),7.9,T,blue,"right")
 for(k in 1:4)s(x+c(27,92,166,224)[k],274,c("Direct","Revised hit","Revised miss","Total")[k],7.55,T,muted)
 for(k in 1:2){
  y<-c(291,317)[k]
  s(x+27,y,c("Hit","Miss")[k],8,T)
  for(j in 1:2){
   xx<-x+c(92,166)[j];ix<-(k-1)*2+j
   box(xx-36,y-12,72,24,c("#DBE8F3","#FCE7DC","#D4F1EB","#E9EFF4")[ix])
   cc<-c(blue,rust,teal,muted)[ix]
   s(xx,y-4.5,fm(c(hh,d,g,mm)[ix]),9.1,T,cc)
   s(xx,y+5.1,c("Kept","Displaced","Recovered","Still missed")[ix],7.45,F,cc)
  }
  s(x+224,y,fm(c(h$old,h$n-h$old)[k]),8,T)
 }
 ln(x+c(5,246),c(332,332),guide)
 for(k in 1:4)s(x+c(27,92,166,224)[k],342,c("Total",fm(h$new),fm(h$n-h$new),fm(h$n))[k],8,T)
}
partC<-function(){for(i in 1:2)curves(i,(i-1)*252)}
partD<-function(){
 s(2,260,"d",11,T,black,"left")
 for(i in 1:2)paired((i-1)*252,i)
 ln(c(252,252),c(260,348),guide)
}

name="fig2_paired"
homeDir=root
H=352
dims=c(W,H)
panels=list(a=c(0,0,298,142),b=c(300,0,204,142),c=c(0,147,W,100),d=c(0,251,W,101))
paint=list(forest,bars,partC,partD)
separators=function(){ln(c(3,501),c(144,144),guide);ln(c(3,501),c(249,249),guide)}
source(file.path(dirname(homeDir),"render.R"),local=TRUE,encoding="UTF-8")
