{
library(reshape2)
library(ggplot2)
library(dplyr)
library(parallel)
library(doParallel)
library(e1071)
library(stringr)
library(gridExtra)
library(DescTools)
library(data.table)
library(rstatix)
source('./params.R')
source('./params/DAR_mutant.R')
source('./functions.R')
}

###########################
# preprocess (per day)
###########################

# generate dFrames
gen_dPixels(paste0(root, mydir), overwrite=F)

# detect beats
detectBeats(paste0(root, mydir), overwrite=F)


##############################
# read mydata.dist data
##############################
# read files
myfiles = list.files(path=paste0(root, mydir, 'dPixels_distance/'), pattern='.csv$', full.names=T)
myfiles = myfiles[myfiles!='badtrials.csv']

bf.cont = signal::butter(2, W=1/12.06, type='high')
mydata.dist = 
    lapply(1:length(myfiles), function(k){
       mydata = fread(myfiles[k]) %>% as.data.frame %>% select(-any_of(c('fnum','ID'))) %>% na.omit
       srate = nrow(mydata) / trialduration
       yDistance.diff = signal::filter(bf.cont, mydata$yDistance.diff)
       mydata$yDistance.estimate = cumsum(yDistance.diff)
       mydata
    }) %>% bind_rows

mydata.dist$GENOTYPE = factor(mydata.dist$GENOTYPE, levels=genotype.set)
mydata.dist = na.omit(mydata.dist)


##########################
# HR timecourse
##########################
binwidth = .2
HR.timecourse =
    mydata.dist %>%
    mutate(time = round(time %/% binwidth * binwidth, 1)) %>%
    group_by(uniq_fly, time) %>%
    reframe(DATE=DATE[1], GENOTYPE=GENOTYPE[1], DPE=DPE[1], HR=sum(contraction.peak==1) / length(unique(uniq_trial)) / binwidth)

HR.base = 
    mydata.dist %>%
    group_by(uniq_fly) %>%
    reframe(HR.base = sum(contraction.peak[time>30 & time<60]==1)/30 / length(unique(uniq_trial)))

HR.timecourse = 
    merge(HR.timecourse, HR.base, by='uniq_fly') %>%
    mutate(HR.norm = (HR / HR.base - 1) * 100)

ggplot(subset(HR.timecourse, time>50 & time<80), aes(time, HR)) +
    facet_grid(.~GENOTYPE) +
    theme_classic() +
    theme(text=element_text(size=20), legend.position='None') +
    labs(y='HR (beats/s)', x='time bin (s)') +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_rect(data=puffwindow, mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.25, fill='red') +
    geom_smooth(method='loess', span=.1, col='black')
ggsave(paste0(plotdir, 'HR_timecourse.png'), height=5, width= 1 + 4*length(genotype.set), dpi=300, limitsize=F)

ggplot(subset(HR.timecourse, time>50 & time<80), aes(time, HR.norm)) +
    facet_grid(.~GENOTYPE) +
    theme_classic() +
    theme(text=element_text(size=20), legend.position='None') +
    labs(y='HR (beats/s, relative to average HR of 30-60s)', x='time bin (s)') +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_rect(data=puffwindow, mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.25, fill='red') +
    #geom_smooth(stat='summary', fun.data=mean_cl_boot, aes(group=GENOTYPE, color=GENOTYPE))
    geom_smooth(method='loess', span=.1, col='black')
ggsave(paste0(plotdir, 'HR.norm_timecourse.png'), height=5, width= 1 + 4*length(genotype.set), dpi=300, limitsize=F)

## for dTrpA1...
#uniq_fly.set = unique(HR.timecourse$uniq_fly)
#HR.timecourse = 
#    lapply(1:length(uniq_fly.set), function(u){
#        subdata = subset(HR.timecourse, uniq_fly==uniq_fly.set[u])
#        subdata$HR.norm = with(subdata, (HR / mean(HR[time>=10 & time<60]) - 1) * 100)
#        subdata
#    }) %>% bind_rows
#ggplot(subset(HR.timecourse, time>=10 & time<180), aes(time, HR.norm)) +
#    theme_classic() +
#    theme(text=element_text(size=20), legend.position='None') +
#    labs(y='⊿ HR (%)', x='time bin (s)') +
#    scale_color_manual(values=mycolors) +
#    scale_fill_manual(values=mycolors) +
#    geom_rect(data=puffwindow, mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.2, fill='red') + 
#    geom_smooth(method='loess', span=.1, aes(group=GENOTYPE, color=GENOTYPE, fill=GENOTYPE))
#ggsave(paste0(plotdir, 'HR_timecourse_norm.png'), height=5, width=7, dpi=300, limitsize=F)

##########################
# proceed with different puff windows
##########################
HR.windowave.base =
    mydata.dist %>%
    subset(time>=base.window[1] & time<base.window[2]) %>%
    group_by(uniq_fly) %>%
    mutate(ntrials=length(unique(TRIAL))) %>%
    reframe(DATE=DATE[1], DPE=DPE[1], GENOTYPE=GENOTYPE[1], HR=sum(contraction.peak==1)/diff(base.window)/ntrials[1], bin='base')

ggplot(HR.windowave.base, aes(GENOTYPE, HR, color=GENOTYPE, fill=GENOTYPE)) +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 45, hjust=1)) +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    labs(y='Baseline HR (beats/s)', x='') +
    geom_boxplot(alpha=.3, outlier.shape=NA, lwd=.5) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=1, dotsize=.5)
ggsave(paste0(plotdir,'HR.windowave_base.png'), height=10, width=8, dpi=300)

# stat
ctrl = genotype.set[1]
myalternative = 'two.sided'

## shapiro 
sink(paste0(plotdir, 'HR.windowave_base_shapiro.txt'))
HR.windowave.base %>%
group_by(GENOTYPE) %>%
shapiro_test(HR) %>%
adjust_pvalue(method = "bonferroni") %>% 
add_significance("p.adj")
sink()

## t test
HR.windowave.base %>%
    t_test(HR ~ GENOTYPE) %>%
    capture.output %>%
    writeLines(con=file(paste0(plotdir, 'HR.windowave.base_t.txt')))

## Wilcox test
HR.windowave.base %>%
    wilcox_test(HR ~ GENOTYPE)
    capture.output %>%
    writeLines(con=file(paste0(plotdir, 'HR.windowave.base_wilcox.txt')))

## Dunnett's test
myaov = summary(aov(HR ~ GENOTYPE, data=HR.windowave.base))
capture.output(myaov) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.base_anova.txt')))
dunnet = with(HR.windowave.base, DunnettTest(HR, factor(GENOTYPE, levels=(genotype.set)), alternative=myalternative))
capture.output(dunnet) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.base_dunnet.txt')))

## Dunn's test
kruskal = (kruskal.test(HR ~ GENOTYPE, data=HR.windowave.base))
capture.output(kruskal) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.base_kruskal.txt')))
Dunn = nparcomp::nparcomp(HR ~ GENOTYPE, data=HR.windowave.base, asy.method='mult.t', type='Dunnett', control=ctrl, alternative=myalternative, info=F)
capture.output(Dunn$Analysis) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.base_Dunn.txt')))


for(p in 1:length(puff.windows)){

    puff.window = puff.windows[[p]]

    ### get HR within specified time windows
    HR.windowave.puff = 
        mydata.dist %>%
        subset(time>=puff.window[1] & time<puff.window[2]) %>%
        group_by(uniq_fly) %>%
        mutate(ntrials=length(unique(TRIAL))) %>%
        reframe(DATE=DATE[1], DPE=DPE[1], GENOTYPE=GENOTYPE[1], HR=sum(contraction.peak==1)/diff(puff.window)/ntrials[1], bin='puff')
    HR.windowave = rbind(HR.windowave.base, HR.windowave.puff)
    HR.windowave = na.omit(HR.windowave)

    ggplot(HR.windowave, aes(as.factor(bin), HR, color=as.factor(bin), fill=as.factor(bin))) +
        facet_grid(.~GENOTYPE) +
        scale_color_manual(values=c('base'='black','puff'='red')) +
        scale_fill_manual(values=c('base'='black','puff'='red')) +
        theme_classic() +
        theme(legend.position="None", text=element_text(size=20)) +
        labs(y='HR', x='time bin (s)') +
        geom_boxplot(alpha=.3, lwd=1) +
        geom_line(aes(group=uniq_fly), alpha=.5, col='black')
    ggsave(paste0(plotdir,'HR.windowave_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'.png'), height=5, width=3+1*length(genotype.set), dpi=300)

    # get fly-wise change
    
    HR.windowave.diff =
        HR.windowave %>%
        group_by(uniq_fly) %>%
        reframe(DATE=DATE[1], DPE=DPE[1], GENOTYPE=GENOTYPE[1], HR = (HR[bin=='puff'] / HR[bin=='base'] - 1) * 100)

    ggplot(HR.windowave.diff, aes(GENOTYPE, HR, color=GENOTYPE, fill=GENOTYPE)) +
        theme_classic() +
        theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 45, hjust=1)) +
        scale_color_manual(values=mycolors) +
        scale_fill_manual(values=mycolors) +
        labs(y='⊿ HR (%)', x='') +
        geom_hline(yintercept=0, lty=2) +
        geom_boxplot(alpha=.3, outlier.shape=NA, lwd=.5) +
        geom_dotplot(binaxis = "y", stackdir = "center", alpha=1, dotsize=.5)
    ggsave(paste0(plotdir,'HR.windowave.diff_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.png'), height=6.5, width=1.5+.5*length(unique(HR.windowave.diff$GENOTYPE)), dpi=300)

    # stat
    # n size
    nsize = summary(as.factor(HR.windowave.diff$GENOTYPE)) %>% as.data.frame
    print(nsize)
    write.csv(nsize, paste0(plotdir, 'nsize.csv'), row.names=T)

    # test each genotype
    GENOTYPE.set = unique(HR.windowave.diff$GENOTYPE)
    shapiro.all = NULL
    for(g in 1:length(GENOTYPE.set)){
        # get data
        HR.windowave.diff.g = subset(HR.windowave.diff, GENOTYPE==GENOTYPE.set[g])

        # test normality
        shapiro = shapiro.test(HR.windowave.diff.g$HR)
        shapiro.all = c(shapiro.all, shapiro$p.value)
        capture.output(shapiro) %>% writeLines(con=file(paste0(plotdir,'HR.windowave.diff_shapiro_GENOTYPE',GENOTYPE.set[g],'_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))

        # testing
        if(shapiro$p.value < 0.05){
            wilcox = HR.windowave.diff.g$HR %>% wilcox.test
            capture.output(wilcox) %>% writeLines(con=file(paste0(plotdir,'HR.windowave.diff_wilcox_GENOTYPE',GENOTYPE.set[g],'_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
        } else{
            ttest = HR.windowave.diff.g$HR %>% t.test
            capture.output(ttest) %>% writeLines(con=file(paste0(plotdir,'HR.windowave.diff_ttest_GENOTYPE',GENOTYPE.set[g],'_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
        }
    }

#    # test between genotypes
#    if(min(shapiro.all) > 0.05){
#        ttest = t.test(HR ~ GENOTYPE, data=subset(HR.windowave.diff), alternative=myalternative)
#        capture.output(ttest) %>% writeLines(con=file(paste0(plotdir,'HR.windowave.diff_ttest_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
#    } else{
#        wilcox = wilcox.test(HR ~ GENOTYPE, data=subset(HR.windowave.diff), alternative=myalternative)
#        capture.output(wilcox) %>% writeLines(con=file(paste0(plotdir,'HR.windowave.diff_betweenGeno_wilcox_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
#    }

    if(min(shapiro.all) > 0.05){
        # Dunnett's test
        HR.windowave.diff$GENOTYPE = factor(HR.windowave.diff$GENOTYPE, levels=rev(genotype.set))
        myaov = summary(aov(HR ~ GENOTYPE, data=HR.windowave.diff))
        capture.output(myaov) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.diff_anova_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
        dunnet = with(HR.windowave.diff, DunnettTest(HR, GENOTYPE, alternative=myalternative))
        capture.output(dunnet) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.diff_dunnet_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
    } else{
        # Dunn's test
        HR.windowave.diff$GENOTYPE = factor(HR.windowave.diff$GENOTYPE, levels=genotype.set)
        kruskal = (kruskal.test(HR ~ GENOTYPE, data=HR.windowave.diff))
        capture.output(kruskal) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.diff_kruskal_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
        Dunn = nparcomp::nparcomp(HR ~ GENOTYPE, data=HR.windowave.diff, asy.method='mult.t', type='Dunnett', control=ctrl, alternative=myalternative, info=F)
        capture.output(Dunn$Analysis) %>% writeLines(con=file(paste0(plotdir, 'HR.windowave.diff_Dunn_',puff.windows[[p]][1],'-',puff.windows[[p]][2],'s.txt')))
    }
}
