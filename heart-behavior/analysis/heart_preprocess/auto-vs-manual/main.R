library(ggplot2)
library(stringr)
library(parallel)
library(doParallel)
library(DescTools)
library(rjson)
library(dplyr)

jsondata = fromJSON(file='../../params/general.json')
for(k in 1:length(jsondata))
    assign(names(jsondata[k]), jsondata[[k]], envir=.GlobalEnv)

root = '/media/masato/Heart1/file/heart-behavior_track_conicalchamber/CS_10puffs_230mLmin/'
root_heart = paste0(root, 'heart/')

source('functions.R')

### params
noise.sd = c(0, .25, .5, .75, 1)
mycolor = c(
           'noise_sd0'='gray40',
           'noise_sd0.25'='gray40',
           'noise_sd0.5'='gray40',
           'noise_sd0.75'='gray40',
           'shuffle'='gray40',
           'auto'='blue'
           )
###############################
# main
###############################

### load data
mydata.all =
    list(
        mydata.manual = 
            lapply(1:length(root), function(r){
                source(paste0(root[r], 'params.R'))
                source('../../params/general.R')
                loadData_manual(mydir=paste0(root_heart[r], 'manual/csv/')) %>% mutate(uniq = paste(DATE,GENOTYPE,ID,sep='_'))
            }) %>% bind_rows,
        mydata.auto = 
            lapply(1:length(root), function(r){
                loadData_auto(mydir=paste0(root_heart[r], 'beats/'), mintime=-10, maxtime=20)
            }) %>% bind_rows
        )

uniq.set = NULL
for(x in 1:length(mydata.all)){
    uniq.set.x = unique(mydata.all[[x]]$uniq)
    if(x==1){
        uniq.set = uniq.set.x
    } else{
        uniq.set = intersect(uniq.set, uniq.set.x)
    }
}

mydata.merge = mydata.all[[1]]
for(x in 2:length(mydata.all)){
    mydata.merge = 
        lapply(1:length(uniq.set), function(u){
            out = merge(subset(mydata.merge, uniq==uniq.set[u]),
                        subset(mydata.all[[x]], uniq==uniq.set[u]) %>% select(-any_of(c('uniq', 'time'))),
                        by.x = 'frame')
            out
        }) %>% bind_rows
}


####################
# assess performance in terms of heart rate
####################
mydata.HR =
    mydata.merge %>%
    group_by(uniq) %>%
    reframe(HR.manual = sum(peak.manual)/length(peak.manual)*fps, HR = sum(peak.auto)/length(peak.auto)*fps)
mydata.HR.melt = reshape2::melt(mydata.HR, id.vars = c('uniq'), variable.name='method', value.name='HR')

# plot
ggplot(mydata.HR, aes(HR.manual, HR)) +
    theme_classic() +
    geom_abline(intercept=0, slope=1) +
    geom_point()
ggsave(paste0(root, 'heart/manual/HR_manual-vs-auto.png'), height=5, width=5, dpi=300)

ggplot(mydata.HR.melt, aes(method, HR, color=method)) +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 45, hjust=1)) +
    scale_color_manual(values=c('HR.manual'='black', 'HR'='blue')) +
    scale_fill_manual(values=c('HR.manual'='black', 'HR'='blue')) +
    geom_boxplot(alpha=.3, lwd=.7) +
    geom_line(aes(group=uniq), col='gray60', lwd=.6) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=.5, dotsize=.5, aes(fill=method))
ggsave(paste0(root, 'heart/manual/HR_boxplot.png'), height=5, width=3, dpi=300)


# stat (HR)
error = 
    mydata.HR %>% 
    group_by(uniq) %>%
    reframe(error = (HR/HR.manual-1)*100)
write.csv(error %>% reframe(mean = mean(error), sd = sd(error)), paste0(root, 'heart/manual/HR_percenterror.csv'), row.names=T)

ggplot(error, aes(factor(1), error)) +
    theme_classic() +
    theme(legend.position='None') +
    geom_hline(yintercept = 0, col='gray40') + 
    geom_boxplot(alpha=.2, lwd=.7, outlier.shape=NA) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=.7, dotsize=.5)
ggsave(paste0(root, 'heart/manual/HR_percenterror.png', height=5, width=3, dpi=300)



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
ggsave('plots/algorithms_performance_noise-distribution.png', height=5, width=5, dpi=300)

# plot noise-added rasters
uniq.set = unique(mydata.merge$uniq)
mydata.merge.noiseadded =
   lapply(1:length(uniq.set), function(u){
        mydata.merge.u = subset(mydata.merge, uniq == uniq.set[u])

        # add noise
        out = 
            lapply(1:length(noise.sd), function(i){
                peak.pos = which(mydata.merge.u$peak.manual==1)
                for(p in 1:length(peak.pos)){
                    random.shift = rnorm(1, mean=0, sd=noise.sd[i]) %>% round(0)
                    peak.pos[p] = peak.pos[p] + random.shift
                }
                peak.noise = rep(0, nrow(mydata.merge.u))
                peak.noise[peak.pos] = 1
                peak.noise
            }) %>% bind_cols
        colnames(out) = paste0('peak.noise_sd', noise.sd)

        # shuffle
        peak.manual.shuffle =
            with(mydata.merge.u, sample(peak.manual, size=length(peak.manual), replace=F))
        data.frame(mydata.merge.u, out, peak.manual.shuffle)
    }) %>% bind_rows

mydata.merge.melt = reshape2::melt(mydata.merge.noiseadded, id.vars=c('frame','uniq','time'), value.name='peak', variable.name='algorithm')
mydata.merge.melt$peak = factor(mydata.merge.melt$peak, levels=c(-1,0,1))
mydata.merge.melt$algorithm = factor(mydata.merge.melt$algorithm, levels=rev(levels(mydata.merge.melt$algorithm)))
ggplot(subset(mydata.merge.melt, algorithm %in% c('peak.manual','peak.auto') & time<20), aes(time, algorithm, fill=peak)) +
    facet_wrap(.~uniq, ncol=1) +
    theme_classic() +
    theme(legend.position='None', strip.background = element_blank(), strip.text.x = element_blank()) +
    scale_fill_manual(values=c('0'='gray','-1'='blue','1'='red')) +
    scale_alpha_manual(values=c('0'=0,'-1'=0,'1'=1)) +
    geom_tile(aes(alpha=peak), col='white')
ggsave('plots/raster_noisesd0.25.png', height=5, width=10, dpi=300)


### raster plot
mydata.merge.melt = reshape2::melt(mydata.merge, id.vars=c('frame','time','uniq'), value.name='peak', variable.name='algorithm')
mydata.merge.melt$peak = factor(mydata.merge.melt$peak, levels=c(-1,0,1))
mydata.merge.melt$algorithm = with(mydata.merge.melt,
                                        factor(algorithm, levels=rev(unique(algorithm))))
ggplot(subset(mydata.merge.melt, time>=50 & time<80), aes(time, algorithm, fill=peak)) +
    facet_wrap(.~uniq, ncol=2) +
    theme_classic() +
    theme(legend.position='None', strip.background = element_blank(), strip.text.x = element_blank()) +
    scale_fill_manual(values=c('0'='gray','-1'='blue','1'='red')) +
    scale_alpha_manual(values=c('0'=0,'-1'=0,'1'=1)) +
    geom_tile(aes(alpha=peak), col='white')
ggsave('plots/raster.png', height=5, width=10, dpi=300)

