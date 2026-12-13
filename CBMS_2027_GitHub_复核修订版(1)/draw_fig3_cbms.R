#!/usr/bin/env Rscript
library(grid)

args <- commandArgs(trailingOnly=TRUE)
script_arg <- grep('^--file=',commandArgs(FALSE),value=TRUE)
home <- if(length(script_arg)) dirname(normalizePath(sub('^--file=','',script_arg[1]),winslash='/')) else getwd()
out <- if(length(args)) args[1] else file.path(home,'figures')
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

W <- 182
H <- 85
ink <- '#153451'; muted <- '#536C80'; line <- '#B8C9D4'; white <- '#FFFFFF'
blue <- '#2E5A88'; light_blue <- '#ECF4FA'; pale <- '#F5F8FA'
teal <- '#2E8B6E'; light_teal <- '#DDEFEA'; rust <- '#C05A2E'; light_rust <- '#F4E8E2'
X <- function(x) unit(x,'mm')
Y <- function(y) unit(H-y,'mm')
text <- function(s,x,y,size=7.2,col=ink,bold=FALSE,just='left') {
  grid.text(s,X(x),Y(y),just=just,
            gp=gpar(fontfamily='Arial',fontsize=max(8,size),lineheight=1.12,col=col,fontface=if(bold) 'bold' else 'plain'))
}
rect <- function(x,y,w,h,fill=NA,col=NA,lwd=.72) {
  grid.rect(X(x+w/2),Y(y+h/2),X(w),X(h),gp=gpar(fill=fill,col=col,lwd=lwd))
}
path <- function(x,y,col=line,lwd=.72,lty=1) {
  grid.lines(X(x),Y(y),gp=gpar(col=col,lwd=lwd,lty=lty,lineend='round'))
}
header <- function(x,y,w,id,title) {
  rect(x,y,w,7.15,ink)
  text(id,x+2,y+3.65,9.1,white,TRUE)
  text(title,x+7.9,y+3.65,8.45,white,TRUE)
}
commas <- function(x) formatC(x,format='d',big.mark=',')
signed <- function(x) if(abs(x)<.005) '0.00' else sprintf('%+.2f',x)
point <- function(x,y,color,filled=TRUE) {
  grid.circle(X(x),Y(y),X(.72),gp=gpar(fill=if(filled) color else white,col=color,lwd=.96))
}

effect_panel <- function() {
  header(2,2,95.5,'a','Which component improves Top-5 coverage?')
  text('Frozen BGE ablation on the official test (n = 5,486)',4.4,13.25,7.6,ink,TRUE)
  text('Intervention by comparator',4.4,18.6,7.0,muted,TRUE)
  text('Change (pp)',56.9,18.6,7.0,muted,TRUE,'centre')
  text('Estimate [95% CI]',95.35,18.6,8.0,muted,TRUE,'right')
  axis_x <- function(x) 42.1 + (x+.70)*11.75
  block <- function(y,label,hits) {
    rect(3.5,y-1.85,92.9,3.70,light_blue)
    text(sprintf('vs %s (%s hits)',label,commas(hits)),4.4,y,7.0,blue,TRUE)
  }
  block(23.0,'direct BGE',baseline_hits[1])
  block(48.0,'frequency-adjusted fusion',baseline_hits[4])
  block(59.45,'matched last-seat rule',baseline_hits[5])
  for(range in list(c(26.5,44.7),c(51.3,56.25),c(62.65,68.95)))
    path(rep(axis_x(0),2),range,'#7A92A5',.74,2)
  plot_y <- c(29.3,35.7,42.1,54.1,65.7)
  arm_labels <- c('Frequency only','Three-source fusion','Adjusted fusion',
                  'Consensus replacement','Consensus replacement')
  arm_colors <- c(rust,teal,teal,teal,blue)
  for(i in seq_len(nrow(rows))) {
    y <- plot_y[i]; r <- rows[i,]; color <- arm_colors[i]
    text(arm_labels[i],4.4,y-1.05,8.0,ink,i==2)
    text(sprintf('%s hits  |  %d gains / %d losses',commas(arm_hits[i]),r$gains,r$losses),
         4.4,y+1.80,8.0,muted)
    ends <- axis_x(c(r$ci_low_pp,r$ci_high_pp))
    path(ends,rep(y,2),color,1.26,if(i==5) 2 else 1)
    for(x in ends) path(rep(x,2),y+c(-.71,.71),color,.77)
    if(i==5) point(axis_x(r$delta_pp),y,color,FALSE) else {
      orientation <- if(i==1) -1 else 1
      x_mid <- axis_x(r$delta_pp)
      grid.polygon(X(x_mid+c(-.7,.7,0)),Y(y+orientation*c(.52,.52,-.72)),
                   gp=gpar(col=NA,fill=color))
    }
    text(sprintf('%s [%.2f, %.2f]',signed(r$delta_pp),r$ci_low_pp,r$ci_high_pp),
         95.35,y,7.1,color,i==2,'right')
  }
  path(axis_x(c(-.6,2)),rep(69.55,2),'#819BAD',.70)
  for(tick in c(-.5,0,.5,1,1.5)) {
    x <- axis_x(tick)
    path(rep(x,2),c(69.55,70.5),'#819BAD',.65)
    text(format(tick,trim=TRUE),x,72.45,7.0,muted,FALSE,'centre')
  }
  rect(3.5,76.15,92.9,6.45,pale,line,.62)
  text(sprintf('Matched rules: %s hits each; %d gains and %d losses',
               commas(arm_hits[5]),rows$gains[5],rows$losses[5]),4.65,78.32,7.1,ink,TRUE)
  text('Same proposals and thresholds for both rules.',4.65,80.81,7.0,muted)
}

decomposition_panel <- function() {
  header(101.15,2,78.85,'b','Low-frequency case transitions')
  text(sprintf('Low-frequency test group  |  n = %d',lf$n),103.35,13.25,7.6,ink,TRUE)
  bx <- 103.35
  text(sprintf('Initially missed (%d): recovery by source coverage',initial),bx,20.2,8,ink,TRUE)
  text('Reference in any source Top-5?',bx,25.5,8,muted,TRUE)
  text('Recovered',177.35,25.5,8,muted,TRUE,'right')
  rate <- 100*recovered/group_size
  tick_max <- max(25,ceiling(max(rate)/25)*25)
  x <- function(pct) 136.8+21.4*pct/tick_max
  ticks <- seq(0,tick_max,length.out=3)
  for(tick in ticks) path(rep(x(tick),2),c(29.1,46.7),line,.58)
  for(i in seq_along(group_size)) {
    yy <- c(33.2,43.7)[i]
    text(c('No source','At least one source')[i],bx,yy-1.45,8,ink,TRUE)
    text(sprintf('%d still missing',still_missing[i]),bx,yy+2.35,8,muted)
    rect(x(0),yy-1.55,x(rate[i])-x(0),3.10,teal)
    text(sprintf('%d/%d  (%.1f%%)',recovered[i],group_size[i],rate[i]),177.35,
         yy,8,teal,TRUE,'right')
  }
  path(x(range(ticks)),rep(46.7,2),line,.70)
  for(tick in ticks) text(sprintf('%g%%',tick),x(tick),50,8,muted,just='centre')
  path(c(bx,177.75),rep(54.3,2),'#C4D2DC',.78)
  text(sprintf('Initially covered (%d): what stayed in the list?',initial_hits),bx,59.1,8,ink,TRUE)
  rect(bx,63.0,35.5,8.9,light_blue,line,.65)
  rect(142.2,63.0,35.55,8.9,light_rust,line,.65)
  text(sprintf('%d/%d retained',initial_hits-lost,initial_hits),bx+17.75,67.45,8,blue,TRUE,'centre')
  text(sprintf('%d/%d displaced',lost,initial_hits),159.98,67.45,8,rust,TRUE,'centre')
  rect(102.65,76.15,76.05,6.45,light_teal,line,.62)
  text(sprintf('%d recovered, %d displaced: %+d net hits (%d to %d)',sum(recovered),lost,
               sum(recovered)-lost,initial_hits,final_hits),103.75,79.4,7.2,teal,TRUE)
}

draw <- function() {
  grid.newpage()
  rect(0,0,W,H,white)
  effect_panel()
  decomposition_panel()
}

for(ext in c('pdf','eps','svg','png','tiff','gray')) {
  file <- file.path(out,paste0('fig3_bge.',if(ext=='gray') 'gray.tiff' else ext))
  switch(ext,pdf=cairo_pdf(file,width=W/25.4,height=H/25.4),
         eps=cairo_ps(file,width=W/25.4,height=H/25.4,onefile=FALSE),
         svg=svg(file,width=W/25.4,height=H/25.4),
         tiff=tiff(file,width=W,height=H,units='mm',res=300,compression='lzw',type='cairo'),
         gray=tiff(file,width=W,height=H,units='mm',res=600,compression='lzw',type='cairo'),
         png=png(file,width=W,height=H,units='mm',res=380,type='cairo'))
  draw()
  invisible(dev.off())
}
message('Fig. 3 exported. Verified five paired contrasts, low-frequency membership and net recovery.')
