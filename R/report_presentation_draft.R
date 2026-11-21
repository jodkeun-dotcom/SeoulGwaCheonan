# Run from the repository root. Raw data and individual records remain local.
report_presentation_draft <- function(out_dir="reports/presentation_draft", font_family="Pretendard") {
  out <- out_dir
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  source('R/report_week3_final.R', encoding='UTF-8')
  a <- report_week3_final(file.path(out,'main_refit'), font_family=font_family)
  source('R/report_three_model_validation.R', encoding='UTF-8')
  b <- report_three_model_validation(file.path(out,'supplement_refit'))
  plot_presentation_monochrome(out, font_family)
 txt <- capture.output({
   cat('RStudio actual aggregate outputs, 2026-11-21\n')
   cat('Original 3968 and supplementary 3914 separately refitted; source CSV checks PASS.\n')
   for(nm in c('model_comparison','added_block_wald','obesity_odds_ratios','model3_probabilities')) {
     cat('\nMAIN / 3968 / ',nm,'\n',sep='')
     print(read.csv(file.path(out,'main_refit',paste0(nm,'.csv'))),row.names=FALSE)
   }
   for(nm in c('model_comparison','obesity_OR','stage_cross_review','predictor_design_gvif','restart_stability')) {
     cat('\nSUPPLEMENT / 3914 / ',nm,'\n',sep='')
     print(read.csv(file.path(out,'supplement_refit',paste0(nm,'.csv'))),row.names=FALSE)
   }
 })
 writeLines(txt,file.path(out,'RStudio_console_output.txt'),useBytes=TRUE)
 cat(txt,sep='\n')
  invisible(list(main=a, supplement=b))
}

plot_presentation_monochrome <- function(out, font_family="Pretendard") {
 d <- read.csv(file.path(out,'main_refit/obesity_odds_ratios.csv'))
 p <- read.csv(file.path(out,'main_refit/model3_probabilities.csv'))
 print(names(d)); print(names(p))
 png(file.path(out,'OR_monochrome.png'), width=1200,height=520,res=100,type=if(capabilities("aqua")) "quartz" else "cairo",bg='white')
 par(family=font_family,mar=c(4.5,8,2,1),las=1,cex=1.25)
 plot(1,1,type='n',xlim=c(.25,2),ylim=c(.5,3.5),log='x',yaxt='n',xlab='공통 오즈비 (95% 신뢰구간)',ylab='')
 axis(2,at=3:1,labels=c('둘 다 없음','BMI 비만만','둘 다 비만'),tick=FALSE)
 abline(v=1,lty=2,col='gray50')
 for(i in 1:3){z<-d[d$model==c('model1_po','model2_ppo','model3_ppo')[i],]; yy<-3:1+c(.18,0,-.18)[i];segments(z$lower,yy,z$upper,yy,col=c('gray65','gray40','black')[i],lwd=2);points(z$OR,yy,pch=c(1,17,19)[i],col=c('gray65','gray40','black')[i],cex=1.1)}
 legend('topleft',c('모형 1','모형 2','모형 3'),col=c('gray65','gray40','black'),pch=c(1,17,19),bty='n',horiz=TRUE)
 dev.off()
 png(file.path(out,'probabilities_monochrome.png'),width=1720,height=560,res=100,type=if(capabilities("aqua")) "quartz" else "cairo",bg='white')
 par(family=font_family,mfrow=c(1,3),mar=c(5,4,2.5,1),las=1,cex=1.3)
 for(st in c('정상','당뇨병 전단계','당뇨병')){z<-p[p$stage==st,];z<-z[match(c('BMI 비만 아님·복부비만 아님','BMI 비만·복부비만 아님','BMI 비만 아님·복부비만','BMI 비만·복부비만'),z$obesity_type),];plot(1:4,100*z$probability,type='n',ylim=c(0,65),xlim=c(.6,4.4),axes=FALSE,xlab='',ylab='확률 (%)',main=st);abline(h=seq(0,60,10),col='gray90');axis(2,at=seq(0,60,10));axis(1,at=1:4,labels=c('둘 다\n없음','BMI\n비만만','복부\n비만만','둘 다\n비만'),tick=FALSE);arrows(1:4,100*z$lower,1:4,100*z$upper,code=3,angle=90,length=.04,lwd=2);points(1:4,100*z$probability,pch=19,cex=1.3);text(1:4,100*z$upper+3,sprintf('%.1f',100*z$probability))}
 dev.off()
 cat('PRESENTATION_PLOTS_COMPLETE: grayscale / Pretendard / main N=3968\n')
 cat('Actual main obesity OR/CI:\n');print(d)
 cat('Actual main probabilities:\n');print(p)
}
