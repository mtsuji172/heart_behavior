library(reshape2)
library(ggplot2)
library(dplyr)
library(parallel)
library(doParallel)
library(e1071)
library(seewave)
library(stringr)
library(gridExtra)
library(wavelets)
library(DescTools)
source('./params.R')
source('./params/CS_puff1s.R')
source('./functions.R')

###########################
# preprocess (per day)
###########################

# generate dFrames
gen_dPixels(root, overwrite=F)

# detect beats
detectBeats(root, overwrite=F)


##############################
# read mydata.dist data
##############################
# read files
myfiles = list.files(path=paste0(root,'dPixels_distance/'), pattern='.csv$')
myfiles = myfiles[myfiles!='badtrials.csv']
myfiles = paste0(root,'dPixels_distance/', myfiles)

mydata.dist = 
    lapply(1:length(myfiles), function(k){
       mydata = read.csv(myfiles[k]) %>% select(-any_of(c('fnum','ID')))
       srate = nrow(mydata) / trialduration
       bf.cont = bf.cont = signal::butter(2, W=1/(srate/2), type='high')
       yDistance.diff = signal::filter(bf.cont, mydata$yDistance.diff)
       yDistance.estimate = cumsum(yDistance.diff)
       yDistance.estimate.z = (yDistance.estimate - mean(yDistance.estimate)) / sqrt(var(yDistance.estimate))
       mydata$yDistance.estimate = yDistance.estimate
       mydata
    }) %>% bind_rows

##########################
# HR timecourse (1s-bin)
##########################
HR.timecourse = get_timecourse(subset(mydata.dist) , zscore=F)
ggplot(subset(HR.timecourse, time>=10 & time<120), aes(time, HR)) +
    theme_classic() +
    theme(text=element_text(size=20), legend.position='None') +
    labs(y='HR (beats/s)', x='time bin (s)') +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_vline(xintercept=seq(puff.window[1], puff.window[2]) %>% head(-1)) +
    geom_smooth(stat='summary', fun.data=mean_cl_boot, aes(group=GENOTYPE, color=GENOTYPE))
ggsave(paste0(plotdir, 'HR_timecourse.png'), height=5, width= 10, dpi=300, limitsize=F)

##########################
# proceed with different puff windows
##########################

for(p in 1:length(puff.windows)){

    puff.window = puff.windows[[p]]

    ### get HR within specified time windows
    HR.windowave = rbind(
                          data.frame(get_windowave(mydata.dist, base.window), bin='base'),
                          data.frame(get_windowave(mydata.dist, puff.window), bin='puff')
                          )
    HR.windowave = na.omit(HR.windowave)
    ggplot(HR.windowave, aes(as.factor(bin), HR, color=as.factor(bin), fill=as.factor(bin))) +
        scale_color_manual(values=c('base'='black','puff'='red')) +
        scale_fill_manual(values=c('base'='black','puff'='red')) +
        theme_classic() +
        theme(legend.position="None", text=element_text(size=20)) +
        labs(y='HR', x='time bin (s)') +
        geom_boxplot(alpha=.3, lwd=1) +
        geom_line(aes(group=uniq_fly), alpha=.5, col='black')
    ggsave(paste0(plotdir,'HR.windowave_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'.png'), height=5, width=2.5, dpi=300)

    # get fly-wise change
    uniq_fly.set = unique(HR.windowave$uniq_fly)
    HR.windowave.diff = 
       lapply(1:length(uniq_fly.set), function(k){
                  subdata = subset(HR.windowave, uniq_fly==uniq_fly.set[k])
                  if(nrow(subdata)==2){
                      out = subset(subdata[1,], select=-c(bin))
                      out$HR = with(subdata, (HR[bin=='puff'] / HR[bin=='base'] - 1) * 100)
                      out
                  }
       }) %>% bind_rows
    HR.windowave.diff.melt = reshape2::melt(HR.windowave.diff, id.vars=colnames(HR.windowave.diff)[colnames(HR.windowave.diff)!='HR'], variable.name='timing', value.name='HR')
    ggplot(HR.windowave.diff.melt, aes(GENOTYPE, HR, color=GENOTYPE, fill=GENOTYPE)) +
        theme_classic() +
        theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 30, hjust=1)) +
        scale_color_manual(values=mycolors) +
        scale_fill_manual(values=mycolors) +
        labs(y='⊿ HR (%)', x='') +
        geom_hline(yintercept=0, lty=2) +
        geom_boxplot(alpha=.3, outlier.shape=NA, lwd=1) +
        geom_dotplot(binaxis = "y", stackdir = "center", alpha=1, dotsize=.5)
    ggsave(paste0(plotdir,'HR.windowave.diff_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.png'), height=5, width=2, dpi=300)

    # stat
    # n size
    nsize = summary(as.factor(HR.windowave.diff$GENOTYPE)) %>% as.data.frame
    print(nsize)
    write.csv(nsize, paste0(plotdir, 'nsize.csv'), row.names=T)

    # Student's t-test
    ttest = HR.windowave.diff$HR %>% t.test
    saveRDS(ttest, file=paste0(plotdir, 'HR.windowave.diff_ttest_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.rds'))
    capture.output(ttest) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.diff_ttest_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s_summary.txt')))

}
