library(dplyr)
library(ggplot2)
library(stringr)
library(parallel)
library(doParallel)
library(DescTools)
library(data.table)
library(rstatix)
source('params/CS.R')
source('params.R')
source('functions.R')

###############################
# params
###############################
noise.sd = c(0, .25, .5, .75)
mycolor = c(
           'noise_sd0'='gray40',
           'noise_sd0.25'='gray40',
           'noise_sd0.5'='gray40',
           'noise_sd0.75'='gray40',
           'shuffle'='gray40',
           'dPixels_distance'='blue'
           )

###############################
# main
###############################

### load data
mydata.dist.all =
    list(
            mydata.dist.manual = loadData_manual(paste0(mydir, '/manual/track/'), 50, 70),
            mydata.dist.dPixels_distance = loadData_dPixels_distance(paste0(mydir, 'dPixels_distance/'), 50, 70)
        )

uniq_trial.set = NULL
for(x in 1:length(mydata.dist.all)){
    uniq_trial.set.x = unique(mydata.dist.all[[x]]$uniq_trial)
    if(x==1){
        uniq_trial.set = uniq_trial.set.x
    } else{
        uniq_trial.set = intersect(uniq_trial.set, uniq_trial.set.x)
    }
}

mydata.dist.merge = mydata.dist.all[[1]]
for(x in 2:length(mydata.dist.all)){
    mydata.dist.merge = 
        lapply(1:length(uniq_trial.set), function(u){
            out = merge(subset(mydata.dist.merge, uniq_trial==uniq_trial.set[u]),
                        subset(mydata.dist.all[[x]], uniq_trial==uniq_trial.set[u]) %>% select(-any_of(c('uniq_trial', 'time'))),
                        by.x = 'frame')
            out
        }) %>% bind_rows
}


####################
# raster plot, with noise
####################

### add noise
# plot noise distribution
noise.dist = 
    lapply(1:length(noise.sd), function(n){
        (rnorm(1000, mean=0, sd=noise.sd[n])%>%round(0))
    }) %>% c %>% as.data.frame
colnames(noise.dist) = paste0('noise_sd', noise.sd)
noise.dist.melt = reshape2::melt(noise.dist)
ggplot(noise.dist.melt, aes(as.factor(value))) +
    facet_grid(.~variable) +
    geom_histogram(stat='count')
ggsave(paste0(plotdir, 'algorithms_performance_noise-distribution.png'), height=5, width=5, dpi=300)

# plot noise-added rasters
uniq_trial.set = unique(mydata.dist.merge$uniq_trial)
mydata.dist.merge.noiseadded =
   lapply(1:length(uniq_trial.set), function(u){
        mydata.dist.merge.u = subset(mydata.dist.merge, uniq_trial == uniq_trial.set[u])

        # add noise
        out = 
            lapply(1:length(noise.sd), function(i){
                # randomly shift the original peaks
                peak.pos = which(mydata.dist.merge.u$peak.manual==1)
                for(p in 1:length(peak.pos)){
                    random.shift = rnorm(1, mean=0, sd=noise.sd[i]) %>% round(0)
                    peak.pos[p] = peak.pos[p] + random.shift
                }

                # random shifting can shift a peak outside the original length -> remove
                peak.pos = peak.pos[(peak.pos >= 0) & (peak.pos <= nrow(mydata.dist.merge.u))]

                # create peak.noise
                peak.noise = rep(0, nrow(mydata.dist.merge.u))
                peak.noise[peak.pos] = 1
                peak.noise
            }) %>% bind_cols
        colnames(out) = paste0('peak.noise_sd', noise.sd)

        # shuffle
        peak.manual.shuffle =
            with(mydata.dist.merge.u, sample(peak.manual, size=length(peak.manual), replace=F))
        data.frame(mydata.dist.merge.u, out, peak.manual.shuffle)
    }) %>% bind_rows


### raster plot
mydata.dist.merge.melt = reshape2::melt(mydata.dist.merge, id.vars=c('frame','time','uniq_trial'), value.name='peak', variable.name='algorithm')
mydata.dist.merge.melt$peak = factor(mydata.dist.merge.melt$peak, levels=c(-1,0,1))
mydata.dist.merge.melt$algorithm = with(mydata.dist.merge.melt,
                                        factor(algorithm, levels=rev(unique(algorithm))))
ggplot(subset(mydata.dist.merge.melt, uniq_trial=='20210514_0_0' & time>=50 & time<70), aes(time, algorithm, fill=peak)) +
    facet_wrap(.~uniq_trial, ncol=2) +
    theme_classic() +
    theme(legend.position='None', strip.background = element_blank(), strip.text.x = element_blank()) +
    scale_fill_manual(values=c('0'='gray','-1'='blue','1'='red')) +
    scale_alpha_manual(values=c('0'=0,'-1'=0,'1'=1)) +
    geom_tile(aes(alpha=peak), col='white')
ggsave(paste0(plotdir, 'raster_20210514_0_0.png'), height=2, width=10, dpi=300)


####################
# assess performance in terms of heart rate
####################
### for the other methods
mydata.HR = rbind(
                  data.frame(get_windowave_trial(mydata.dist.merge, c(50,60)), bin='base'),
                  data.frame(get_windowave_trial(mydata.dist.merge, c(60,70)), bin='puff')
                  )
uniq_trial.set = unique(mydata.HR$uniq_trial)
mydata.HR.diff = 
   lapply(1:length(uniq_trial.set), function(k){
              subdata = subset(mydata.HR, uniq_trial==uniq_trial.set[k])
              out = 
                  data.frame(
                             uniq_trial = uniq_trial.set[k],
                             apply(select(subdata,-c('uniq_trial','bin')), 2, function(x){
                                       diff(x) / x[1] * 100
                             }) %>% as.data.frame %>% t
                             )
              out
   }) %>% bind_rows
mydata.HR.melt = reshape2::melt(mydata.HR, id.vars = c('bin','uniq_trial'), variable.name='algorithm', value.name='HR')
mydata.HR.diff.melt = reshape2::melt(mydata.HR.diff, id.vars = c('uniq_trial'), variable.name='algorithm', value.name='HR')

# plot
ggplot(mydata.HR, aes(peak.manual, peak.dPixels_distance)) +
    theme_classic() +
    geom_abline(intercept=0, slope=1) +
    scale_color_manual(values=c('base'='black','puff'='red')) +
    geom_point(aes(color=bin))
ggsave(paste0(plotdir, 'HR_manual-vs-peak.dPixels_distance.png'), height=3.5, width=4, dpi=300)

ggplot(mydata.HR.melt, aes(algorithm, HR)) +
    facet_grid(.~bin) +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 45, hjust=1)) +
    geom_boxplot(alpha=.3, lwd=1) +
    geom_line(aes(group=uniq_trial)) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=1, dotsize=.5)
ggsave(paste0(plotdir, 'HR_algorithms.png'), height=5, width=4, dpi=300)

ggplot(mydata.HR.diff, aes(peak.manual, peak.dPixels_distance)) +
    theme_classic() +
    geom_hline(yintercept=0, lty=2) +
    geom_abline(intercept=0, slope=1) +
#    geom_smooth(method='lm', col='blue') +
    geom_point()
ggsave(paste0(plotdir, 'HR.diff_manual-vs-dPixels_distance.png'), height=5, width=5, dpi=300)

ggplot(mydata.HR.diff.melt, aes(algorithm, HR)) +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 45, hjust=1)) +
    geom_hline(yintercept=0) +
    geom_boxplot(alpha=.3, lwd=1) +
    geom_line(aes(group=uniq_trial)) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=1, dotsize=.5)
ggsave(paste0(mydir, 'HR.diff_algorithms.png'), height=7, width=2.5, dpi=300)


# stat
mydata.HR$error = with(mydata.HR, (peak.dPixels_distance/peak.manual - 1) * 100)
sink(paste0(plotdir, "HR_error.txt"))
    mydata.HR %>%
    group_by(bin) %>%
    t_test(error ~ 1, mu = 0) %>%
    adjust_pvalue(method='bonferroni') %>%
    add_significance('p.adj')
sink()

sink(paste0(plotdir, "HR_cor.txt"))
    mydata.HR %>%
    group_by(bin) %>%
    cor_test(peak.manual, peak.dPixels_distance) %>%
    adjust_pvalue(method='bonferroni') %>%
    add_significance('p.adj')
sink()

mydata.HR.diff$error = with(mydata.HR.diff, peak.dPixels_distance - peak.manual)
sink(paste0(plotdir, "HR.diff_error.txt"))
    mydata.HR.diff %>% t_test(error ~ 1, mu = 0) %>% add_significance('p')
sink()

sink(paste0(plotdir, "HR.diff_cor.txt"))
    mydata.HR.diff %>% cor_test(peak.manual, peak.dPixels_distance) %>% add_significance('p')
sink()
