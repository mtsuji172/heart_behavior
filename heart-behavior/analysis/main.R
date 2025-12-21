library(ggplot2)
library(rjson)
library(DescTools)
library(data.table)
library(rstatix)
library(dplyr)
library(stringr)

jsondata = fromJSON(file='params/general.json')
for(k in 1:length(jsondata))
    assign(names(jsondata[k]), jsondata[[k]], envir=.GlobalEnv)

root = '/media/masato/Heart2/file/heart-behavior_track_conicalchamber/CS_puffstrengths/'
root_heart = paste0(root, 'heart/')
root_behavior = paste0(root, 'behavior/')
source(paste0(root, 'params.R'))
path2plot = paste0(root, 'plot/')

source('params/general.R')
source('heart_preprocess/auto/params.R')
source('heart_preprocess/compare_codes/functions.R')
source('behavior_preprocess/auto/params.R')
source('behavior_preprocess/auto/params_rough.R')
source('behavior_preprocess/auto/functions.R')

trial.colors=c("black","blue4","blue","royalblue","steelblue","steelblue1","lightskyblue","slategray","darkolivegreen1","darkolivegreen3")

##################################################################
# basic diagnosis of heartbeat and behavior
##################################################################

if(file.exists(paste0(path2plot, 'mydata.csv'))){
    mydata = fread(paste0(path2plot, 'mydata.csv')) %>% as.data.frame
} else{

    # list up files and see if any file is missing
    myfiles_wopath_meta = list.files(path=path2meta, pattern='.json$', full.names=F) %>% {gsub(".json","",.)}
    myfiles_wopath_pose = list.files(path=path2svmout, pattern='.csv$', full.names=F) %>% {gsub(".csv","",.)}
    myfiles_wopath_speed = list.files(path=path2speed, pattern='.csv$', full.names=F) %>% {gsub(".csv","",.)}
    myfiles_wopath_heart = list.files(path=path2beat, pattern='.csv$', full.names=F) %>% {gsub(".csv","",.)}
    myfiles_wopath_beatmode  = list.files(path=path2beatmode, pattern='.csv$', full.names=F) %>% {gsub(".csv","",.)}
    myfiles_meta = list.files(path=path2meta, pattern='.json$', full.names=T)
    myfiles_pose = list.files(path=path2svmout, pattern='.csv$', full.names=T)
    myfiles_speed = list.files(path=path2speed, pattern='.csv$', full.names=T)
    myfiles_heart = list.files(path=path2beat, pattern='.csv$', full.names=T)
    myfiles_beatmode  = list.files(path=path2beatmode, pattern='.csv$', full.names=T)
    Nfiles = length(myfiles_meta)
    if(length(myfiles_wopath_pose)!=Nfiles){
        print("missing files!")
        print(path2svmout)
        print(outersect(myfiles_wopath_meta, myfiles_wopath_pose))
        stop()
    }
    if(length(myfiles_wopath_speed)!=Nfiles){
        print("missing files!")
        print(path2speed)
        print(outersect(myfiles_wopath_meta, myfiles_wopath_speed))
        stop()
    }
    if(length(myfiles_wopath_heart)!=Nfiles){
        print("missing files!")
        print(path2beat)
        print(outersect(myfiles_wopath_meta, myfiles_wopath_heart))
        stop()
    }
    if(length(myfiles_wopath_beatmode)!=Nfiles){
        print("missing files!")
        print(path2beatmode)
        print(outersect(myfiles_wopath_meta, myfiles_wopath_beatmode))
        stop()
    }


    # loop over files
    mydata = 
        lapply(1:length(myfiles_meta), function(f){

            print(f)

            ###################
            # metadata
            ###################
            metadata = rjson::fromJSON(file=myfiles_meta[f])

            ###################
            # pose data
            ###################
            pose.f =
                fread(myfiles_pose[f]) %>%
                mutate(uniq = with(metadata, paste(DATE, GENOTYPE, ID, sep='_'))) %>%
                mutate(uniq_frame = paste(uniq,frame,sep='_')) %>%
                select(c('uniq','frame','label','trial','time.rel'))

            # read speed data
            speed.f =
                fread(myfiles_speed[f]) %>%
                subset(node%ni%c('abs_tip','eye')) %>%
                group_by(t) %>%
                reframe(speed = sum(speed)) %>%
                rename(frame = t)

            # merge pose and speed data
            behavior.f =
                merge(pose.f, speed.f, by='frame') %>%
                mutate(
                       speed = if_else(str_detect(label, "walk"), speed, NA),
                       label = factor(if_else(str_detect(label, "groom"), "groom", label), levels=label.set)
                       )


            ###################
            # heartbeat
            ###################
            heart.f = 
                fread(myfiles_heart[f]) %>%
                mutate(
                       GENOTYPE=metadata$GENOTYPE,
                       uniq = with(metadata, paste(DATE, GENOTYPE, ID, sep='_'))
                       )

            beatmode.f = 
               fread(myfiles_beatmode[f]) %>%
                   mutate(
                          direction = ifelse(predictions_raw>0.5, "F", "R")
                          ) %>%
                   select(c("frame", "direction"))

            # merge beat and direction data
            heart.f = merge(heart.f, beatmode.f, by='frame', all=T)

            # direction is NA in frames where peak=0 -> estimate direction in NA frames
            peak_frames = which(heart.f$peak==1 & !is.na(heart.f$direction))
            heart.f$direction[1:head(peak_frames,1)] = heart.f$direction[head(peak_frames,1)] # special case: initial beat
            heart.f$direction[tail(peak_frames,1):nrow(heart.f)] = heart.f$direction[tail(peak_frames,1)] # special case: final beat
            for(p in 1:(length(peak_frames)-1)){
                mid_frame = round(mean(peak_frames[c(p,p+1)]), 0)
                heart.f$direction[peak_frames[p]:mid_frame] = heart.f$direction[peak_frames[p]]
                heart.f$direction[mid_frame:peak_frames[p+1]] = heart.f$direction[peak_frames[p+1]]
                heart.f$predictions_raw[peak_frames[p]:mid_frame] = heart.f$predictions_raw[peak_frames[p]]
                heart.f$predictions_raw[mid_frame:peak_frames[p+1]] = heart.f$predictions_raw[peak_frames[p+1]]
            }

            heart.f$direction = factor(heart.f$direction, levels=c('F','R'))

            ###################
            # merge behavior and heartbeat data
            ###################
            mydata.f = merge(heart.f, select(behavior.f, c("frame","label","speed")), by='frame', all=F) # this messes with uniq>frame row ordering -> fix in the next line
            mydata.f = mydata.f[with(mydata.f, order(uniq, frame)), ]

            # select time window
            mydata.f = subset(mydata.f, time<90 | (!is.na(trial) & time.rel>= -10 & time.rel<=20))

            # save
            mydata.f
        }) %>% rbindlist

    # save merged data
    fwrite(mydata, paste0(path2plot, 'mydata.csv'), row.names=F)
}
mydata$GENOTYPE = factor(mydata$GENOTYPE, levels=genotype.set)

mydata.base = 
    mydata %>%
    subset(time<90) %>%
    group_by(uniq) %>%
    reframe(
            GENOTYPE=GENOTYPE[1],
            speed=sum(speed, na.rm=T),
            walk=sum(label=='walk', na.rm=T) / length(na.omit(label)),
            stop=sum(label=='stop', na.rm=T) / length(na.omit(label)),
            groom=sum(label=='groom', na.rm=T) / length(na.omit(label)),
            HR = sum(peak==1)/length(peak)*fps,
            HR.F.net = sum(peak==1 & direction=='F', na.rm=T)/sum(!is.na(direction))*fps,
            HR.R.net = sum(peak==1 & direction=='R', na.rm=T)/sum(!is.na(direction))*fps,
            Fratio = sum(peak==1 & direction=='F', na.rm=T) / sum(peak==1 & !is.na(direction)),
            HRV = sd(diff(which(peak==1)))
    )


##################################################################
# MAIN
##################################################################

#################################
# diagnosis
#################################

### ethogram
ggplot(mydata %>% subset(time < 90), aes(time, uniq, fill=label)) +
   facet_wrap(.~GENOTYPE, scale='free') +
   theme_bw() +
   theme(text=element_text(size=8),axis.title.y=element_blank(), axis.text.y=element_blank(), axis.ticks.y=element_blank()) +
   geom_tile()  +
   scale_fill_manual(values=ethogram_colors)
ggsave(paste0(path2plot, 'ethogram_time0-90s.png'), height=4, width=12, dpi=300)

ggplot(mydata %>% subset(time.rel>= -10 & time.rel<20 & !is.na(trial)), aes(time.rel, uniq_trial, fill=label)) +
   facet_wrap(GENOTYPE~., scale='free',nrow=1) +
   theme_bw() +
   theme(text=element_text(size=8),axis.title.y=element_blank(), axis.text.y=element_blank(), axis.ticks.y=element_blank()) +
   geom_tile()  +
   scale_fill_manual(values=ethogram_colors)
ggsave(paste0(path2plot, 'ethogram_rel.png'), height=5, width=15, dpi=300)



for(g in unique(mydata$GENOTYPE)){
    ggplot(subset(mydata, GENOTYPE==g & time<90, select=c(uniq,time,peak,direction)), aes(time,uniq,alpha=peak,color=direction,fill=direction)) +
        theme_classic() +
        geom_tile() +
        scale_color_manual(values=c("F"="red", "R"="blue")) +
        scale_fill_manual(values=c("F"="red", "R"="blue"))
    ggsave(paste0(path2plot, 'heartbeat_0-90s_',g,'.png'), height=5, width=15, dpi=300)

    ggplot(subset(mydata, GENOTYPE==g & time.rel>=-10 & time.rel<20, select=c(uniq_trial,time.rel,peak,direction)), aes(time.rel,uniq_trial,alpha=peak,color=direction,fill=direction)) +
        theme_classic() +
        scale_color_manual(values=c("F"="red", "R"="blue")) +
        scale_fill_manual(values=c("F"="red", "R"="blue")) +
        geom_tile(data=subset(mydata, GENOTYPE==g & !is.na(trial) & time.rel>=-10 & time.rel<20 & peak==1, select=c(uniq_trial,time.rel,peak,direction)))
    ggsave(paste0(path2plot, 'heartbeat_time.rel-10-20s_',g,'.png'), height=8, width=15, dpi=300)
}


mydata.base.melt = reshape2::melt(mydata.base, id.vars=c('uniq','GENOTYPE'), variable.name='index')
ggplot(mydata.base.melt, aes(GENOTYPE, value, color=GENOTYPE, fill=GENOTYPE)) +
    facet_wrap(.~index, scale='free', nrow=1) +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 30, hjust=1)) +
    scale_y_continuous(expand = c(0, 0)) +#, limits = c(0, NA)) +
    scale_color_manual(values=genotype.colors) +
    scale_fill_manual(values=genotype.colors) +
    geom_boxplot(alpha=.3, outlier.shape=NA, lwd=0.7) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=.4, dotsize=.5)
ggsave(paste0(path2plot,'base.png'), height=5, width=20, dpi=300)


ggplot(mydata.base.melt %>% subset(index%in%c('walk','stop','groom')), aes(GENOTYPE, value, color=GENOTYPE, fill=GENOTYPE)) +
    facet_wrap(.~index, nrow=1) +
    theme_classic() +
    theme(legend.position="none", text=element_text(size=20), axis.text.x = element_text(angle = 30, hjust=1)) +
    ylim(c(0,1)) +
    scale_color_manual(values=genotype.colors) +
    scale_fill_manual(values=genotype.colors) +
    geom_boxplot(alpha=.3, outlier.shape=NA, lwd=0.7) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=.4, dotsize=.5)
ggsave(paste0(path2plot,'base_behaviorfractions.png'), height=5, width=5, dpi=300)


# per genotype, shapiro
mydata.base.shapiro = 
    mydata.base.melt %>%
    group_by(GENOTYPE, index) %>%
    shapiro_test(value) %>%
    group_by(index) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj")

# between-genotype stat: pair-wise wilcoxon
mydata.base.vs = 
    mydata.base.melt %>%
    group_by(index) %>%
    wilcox_test(value ~ GENOTYPE, detailed=T) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj") %>%
    as.data.frame

# between-genotype stat: pair-wise t-test 
mydata.base.vs = 
    mydata.base.melt %>%
    group_by(index) %>%
    t_test(value ~ GENOTYPE, detailed=T) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj") %>%
    as.data.frame

# between-genotype stat: ANOVA
mydata.base.vs.anova = 
    mydata.base.melt %>%
    group_by(index) %>%
    anova_test(value ~ GENOTYPE) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj")

# between-genotype stat: Kruskal
mydata.base.vs.anova = 
    mydata.base.melt %>%
    group_by(index) %>%
    kruskal_test(value ~ GENOTYPE) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj")

# between-genotype stat: TukeyHSD
mydata.base.vs = 
    mydata.base.melt %>%
    group_by(index) %>%
    tukey_hsd(value ~ GENOTYPE, detailed=T) %>%
    add_significance("p.adj")

# between-genotype stat: Dunn
mydata.base.vs = 
    mydata.base.melt %>%
    group_by(index) %>%
    dunn_test(value ~ GENOTYPE, detailed=T) %>%
    add_significance("p.adj")

# between-genotype stat: Steel
ctrl = 'CS20mL'
index.set = unique(mydata.base$index)
mydata.base.vs =
    lapply(1:length(index.set), function(i){
        nparcomp::nparcomp(value ~ GENOTYPE, data=subset(mydata.base, index==index.set[i]), asy.method='mult.t', type='Dunnett', control=ctrl, info=F)$Analysis %>%
        as.data.frame %>%
        mutate(index=index.set[i]) %>%
        relocate(index, .before =1) %>%
        add_significance("p.Value")
    }) %>% bind_rows

# between-genotype stat: Dunnett
ctrl = 'CS20mL'
index.set = unique(mydata.base$index)
mydata.base.vs =
    lapply(1:length(index.set), function(i){
        with(data=subset(mydata.base, index==index.set[i]), DunnettTest(value, GENOTYPE, control=ctrl))[[1]] %>%
        as.data.frame %>%
        add_rownames(var="comparison") %>%
        mutate(index=index.set[i]) %>%
        relocate(index, .before =1) %>%
        relocate(comparison, .before =2) %>% 
        add_significance("pval")
    }) %>% bind_rows

write.csv(mydata.base.shapiro, paste0(path2plot,'base_shapiro.csv'), row.names=F)
write.csv(mydata.base.vs.anova, paste0(path2plot,'base_statistics_betweenGeno_anova.csv'), row.names=F)
write.csv(mydata.base.vs, paste0(path2plot,'base_statistics_betweenGeno.csv'), row.names=F)

#################################
# time course (per trial)
#################################

timecourse = 
    mydata %>%
    subset(!is.na(trial)) %>%
    mutate(
           time = time %/% binwidth * binwidth,
           time.rel = time.rel %/% binwidth * binwidth
           ) %>%
    group_by(uniq_trial, time.rel) %>%
    reframe(uniq = uniq[1], trial = trial[1], GENOTYPE=GENOTYPE[1],
            speed=sum(speed, na.rm=T),
            walk=sum(label=='walk', na.rm=T) / length(na.omit(label)),
            stop=sum(label=='stop', na.rm=T) / length(na.omit(label)),
            groom=sum(label=='groom', na.rm=T) / length(na.omit(label)),
            HR = sum(peak==1)/length(peak)*fps,
            HR.F = ifelse(sum(direction=='R', na.rm=T)>0, sum(peak==1 & direction=='F', na.rm=T)/sum(direction=='F', na.rm=T)*fps, 0),
            HR.R = ifelse(sum(direction=='R', na.rm=T)>0, sum(peak==1 & direction=='R', na.rm=T)/sum(direction=='R', na.rm=T)*fps, 0),
            HR.F.net = sum(peak==1 & direction=='F', na.rm=T)/sum(!is.na(direction))*fps,
            HR.R.net = sum(peak==1 & direction=='R', na.rm=T)/sum(!is.na(direction))*fps,
            CO.F = -sum(dVolume[!is.na(dVolume) & direction=='F' & dVolume<0], na.rm=T) / sum(!is.na(direction)),
            CO.R = -sum(dVolume[!is.na(dVolume) & direction=='R' & dVolume<0]) / sum(!is.na(direction)),
            Fratio = sum(peak==1 & direction=='F', na.rm=T) / sum(peak==1 & !is.na(direction)),
            HRV = mean(HRV)
    )

# calculate baselines per fly
timecourse.base =
    timecourse %>%
    subset(time.rel>=base.window.rel[1] & time.rel<base.window.rel[2]) %>%
    group_by(uniq_trial) %>%
    reframe(
            speed.base=mean(speed, na.rm=T),
            walk.base=mean(walk, na.rm=T),
            stop.base=mean(stop, na.rm=T),
            groom.base=mean(groom, na.rm=T),
            HR.base=mean(HR, na.rm=T),
            HR.F.base=mean(HR.F, na.rm=T),
            HR.R.base=mean(HR.R, na.rm=T),
            HR.F.net.base=mean(HR.F.net, na.rm=T),
            HR.R.net.base=mean(HR.R.net, na.rm=T),
            CO.F.base=mean(CO.F, na.rm=T),
            CO.R.base=mean(CO.R, na.rm=T),
            Fratio.base=mean(Fratio, na.rm=T),
            HRV.base=mean(HRV, na.rm=T)
    )

# normalize timecourse by baseline per fly
timecourse = 
    merge(timecourse, timecourse.base, by='uniq_trial', all=T) %>%
    mutate(
           speed_norm = (speed / speed.base - 1) * 100,
           walk_norm = (walk / walk.base - 1) * 100,
           stop_norm = (stop / stop.base - 1) * 100,
           groom_norm = (groom / groom.base - 1) * 100,
           HR_norm = (HR / HR.base - 1) * 100,
           HR.F_norm = (HR.F / HR.F.base - 1) * 100,
           HR.R_norm = (HR.R / HR.R.base - 1) * 100,
           HR.F.net_norm = (HR.F.net / HR.F.net.base - 1) * 100,
           HR.R.net_norm = (HR.R.net / HR.R.net.base - 1) * 100,
           CO.F_norm = (CO.F / CO.F.base - 1) * 100,
           CO.R_norm = (CO.R / CO.R.base - 1) * 100,
           Fratio_norm = (Fratio / Fratio.base - 1) * 100,
           HRV_norm = (HRV / HRV.base - 1) * 100
           ) %>%
    select(!contains("base")) %>%
    select(-'uniq_trial')

# melt & plot
timecourse.melt = reshape2::melt(timecourse, id.vars=c('uniq','trial','time.rel','GENOTYPE'))
for(myvariable in unique(timecourse.melt$variable)){
    myplot = 
        ggplot(timecourse.melt %>% subset(variable==myvariable & time.rel>=-10 & time.rel<20), aes(time.rel, value, color=GENOTYPE, fill=GENOTYPE)) +
            facet_grid(trial~.) +
            theme_classic() +
            theme(text=element_text(size=20), legend.position='None') +
            scale_color_manual(values = genotype.colors) +
            scale_fill_manual(values = genotype.colors) +
            geom_vline(xintercept=0) +
            geom_smooth(method='loess', span=.075)
    if(sum(grep('_norm',myvariable))==1)
        myplot = myplot + geom_hline(yintercept=0, lty=2)
    if(myvariable %in% c('walk','groom','stop'))
        myplot = myplot + scale_y_continuous(expand = c(0, 0), limits = c(0,1))
    ggsave(plot = myplot, filename = paste0(path2plot, myvariable,'_timecourse_trial.png'), width=7, height=20, dpi=300)
}


#################################
# time course
#################################

timecourse = 
    mydata %>%
    subset(!is.na(trial)) %>%
    mutate(
           time = time %/% binwidth * binwidth,
           time.rel = time.rel %/% binwidth * binwidth
           ) %>%
    group_by(uniq, time.rel) %>%
    reframe(
            GENOTYPE = GENOTYPE[1],
            speed = sum(speed, na.rm=T),
            walk = sum(label=='walk', na.rm=T) / length(na.omit(label)),
            stop = sum(label=='stop', na.rm=T) / length(na.omit(label)),
            groom = sum(label=='groom', na.rm=T) / length(na.omit(label)),
            HR = sum(peak==1)/length(peak)*fps,
            HR.F = ifelse(sum(direction=='F', na.rm=T)>0, sum(peak==1 & direction=='F', na.rm=T)/sum(direction=='F', na.rm=T)*fps, 0),
            HR.R = ifelse(sum(direction=='R', na.rm=T)>0, sum(peak==1 & direction=='R', na.rm=T)/sum(direction=='R', na.rm=T)*fps, 0),
            HR.F.net = sum(peak==1 & direction=='F', na.rm=T)/sum(!is.na(direction))*fps,
            HR.R.net = sum(peak==1 & direction=='R', na.rm=T)/sum(!is.na(direction))*fps,
            CO.F = -sum(dVolume[!is.na(dVolume) & direction=='F' & dVolume<0], na.rm=T) / sum(!is.na(direction)),
            CO.R = -sum(dVolume[!is.na(dVolume) & direction=='R' & dVolume<0]) / sum(!is.na(direction)),
            Fratio = sum(peak==1 & direction=='F', na.rm=T) / sum(peak==1 & !is.na(direction)),
            HRV = mean(HRV, na.rm=T)
            ) %>%
    mutate(CO.Fratio = CO.F/(CO.F+CO.R))


# calculate baselines per fly
timecourse.base =
    timecourse %>%
    subset(time.rel>=base.window.rel[1] & time.rel<base.window.rel[2]) %>%
    group_by(uniq) %>%
    reframe(
            speed.base = mean(speed, na.rm=T),
            walk.base = mean(walk, na.rm=T),
            stop.base = mean(stop, na.rm=T),
            groom.base = mean(groom, na.rm=T),
            HR.base = mean(HR, na.rm=T),
            HR.F.base = mean(HR.F, na.rm=T),
            HR.R.base = mean(HR.R, na.rm=T),
            HR.F.net.base = mean(HR.F.net, na.rm=T),
            HR.R.net.base = mean(HR.R.net, na.rm=T),
            CO.F.base = mean(CO.F, na.rm=T),
            CO.R.base = mean(CO.R, na.rm=T),
            CO.Fratio.base = mean(CO.Fratio, na.rm=T),
            Fratio.base = mean(Fratio, na.rm=T),
            HRV.base = mean(HRV, na.rm=T)
    )

# normalize timecourse by baseline per fly
timecourse = 
    merge(timecourse, timecourse.base, by='uniq', all=T) %>%
    mutate(
           speed_norm = (speed / speed.base - 1) * 100,
           walk_norm = (walk / walk.base - 1) * 100,
           stop_norm = (stop / stop.base - 1) * 100,
           groom_norm = (groom / groom.base - 1) * 100,
           HR_norm = (HR / HR.base - 1) * 100,
           HR.F_norm = (HR.F / HR.F.base - 1) * 100,
           HR.R_norm = (HR.R / HR.R.base - 1) * 100,
           HR.F.net_norm = (HR.F.net / HR.F.net.base - 1) * 100,
           HR.R.net_norm = (HR.R.net / HR.R.net.base - 1) * 100,
           CO.F_norm = (CO.F / CO.F.base - 1) * 100,
           CO.R_norm = (CO.R / CO.R.base - 1) * 100,
           CO.Fratio_norm = (CO.Fratio / CO.Fratio.base - 1) * 100,
           Fratio_norm = (Fratio / Fratio.base - 1) * 100,
           HRV_norm = (HRV / HRV.base - 1) * 100
           ) %>%
    select(!contains("base"))

timecourse.melt = reshape2::melt(timecourse, id.vars=c('uniq','time.rel','GENOTYPE'), variable.name="index")

# plot
for(myindex in unique(timecourse.melt$index)){
    myplot = 
        ggplot(timecourse.melt %>% subset(index==myindex & time.rel>=-10 & time.rel<20), aes(time.rel, value, color=GENOTYPE, fill=GENOTYPE)) +
            facet_wrap(GENOTYPE~., nrow=1) +
            theme_classic() +
            theme(text=element_text(size=20), legend.position='None') +
            geom_vline(xintercept=0) +
            scale_color_manual(values = genotype.colors) +
            scale_fill_manual(values = genotype.colors) +
            #geom_smooth(stat='summary', fun.data=mean_cl_boot)
            geom_smooth(method='loess', span=.075)
    if(sum(grep('_norm',myindex))==1)
        myplot = myplot + geom_hline(yintercept=0, lty=2)
    if(myindex %in% c('walk','groom','stop'))
        myplot = myplot + scale_y_continuous(expand = c(0, 0), limits = c(0,1))
    ggsave(plot = myplot, filename = paste0(path2plot, myindex,'_timecourse.png'), width=10, height=5, dpi=300)
}

for(myindex in unique(timecourse.melt$index)){
    myplot = 
        ggplot(timecourse.melt %>% subset(index==myindex & time.rel>=-2 & time.rel<=2), aes(time.rel, value, color=GENOTYPE, fill=GENOTYPE)) +
            facet_wrap(GENOTYPE~., nrow=1) +
            theme_classic() +
            theme(text=element_text(size=14), legend.position='None') +
            geom_vline(xintercept=0) +
            scale_color_manual(values = genotype.colors) +
            scale_fill_manual(values = genotype.colors) +
            geom_smooth(method='loess', span=.2)
    if(sum(grep('_norm',myindex))==1)
        myplot = myplot + geom_hline(yintercept=0, lty=2)
    if(myindex %in% c('walk','groom','stop'))
        myplot = myplot + scale_y_continuous(expand = c(0, 0), limits = c(0,1))
    ggsave(plot = myplot, filename = paste0(path2plot, myindex,'_timecourse_zoom.png'), width=6, height=3.5, dpi=300)
}

statistics.df =
    timecourse.melt %>%
    subset(time.rel>=0) %>%
    group_by(GENOTYPE, index, time.rel) %>%
    wilcox_test(value~1, mu=0, detailed=T) %>%
    adjust_pvalue(method = "fdr") %>%
    add_significance("p.adj") %>%
    mutate(
           sign = ifelse(p>=.05,"",ifelse(estimate>0, "+", "-")),
           GENOTYPE = factor(GENOTYPE, levels=genotype.set)
    )
fwrite(statistics.df, paste0(path2plot, "timecourse_binwise_stat.csv"), row.names=F)

index.norm.set = unique(timecourse.melt$index)
index.norm.set = index.norm.set[grep('norm', index.norm.set)]
for(myindex in unique(timecourse.melt$index)){
    myplot = 
        ggplot(statistics.df %>% subset(index==myindex), aes(time.rel, GENOTYPE, color=as.factor(sign), fill=as.factor(sign), alpha=p.adj.signif)) +
            theme_classic() +
            theme(text=element_text(size=12), legend.position='None') +
            scale_y_discrete(limits = rev(levels(statistics.df$GENOTYPE))) +
            scale_fill_manual(values = c("+"="red","-"="blue")) +
            scale_alpha_manual(values = c("ns"=0, "*"=1, "**"=1, "***"=1, "****"=1)) +
            geom_tile(lwd=0)
    ggsave(plot = myplot, filename = paste0(path2plot, myindex,'_timecourse_stat.png'), width=8, height=1, dpi=300)
}


#################################
# mean calculation
#################################
puff.windows.rel = list("speed_norm"=list(c(0,10)),
                        "walk_norm"=list(c(0,10)),
                        "stop_norm"=list(c(.6,.8),c(1,10)),
                        "groom_norm"=list(c(0,3), c(3,10)),
                        "HR_norm"=list(c(.2,.8),c(4,20)),
                        "HR.F.net_norm"=list(c(2,5)),
                        "HR.R.net_norm"=list(c(2,5)),
                        "Fratio_norm"=list(c(2,5)),
                        "HRV_norm"=list(c(0,1),c(1,10)))

mydata.change =
    lapply(1:length(puff.windows.rel), function(p){
        mywindow.parent = puff.windows.rel[[p]]
        index = names(puff.windows.rel)[p] 

        mydata.change.p = NULL
        count = 1
        for(mywindow in mywindow.parent){

            mydata.change.p.w =
                timecourse %>%
                filter_all(all_vars(!is.infinite(.))) %>%
                subset(time.rel>=mywindow[1] & time.rel<=mywindow[2]) %>%
                select(all_of(c('GENOTYPE','uniq',index))) %>%
                rename(value = index) %>%
                group_by(uniq) %>%
                reframe(GENOTYPE=GENOTYPE[1], value = mean(value, na.rm=T)) %>%
                mutate(
                       index = paste0(index,'_',count),
                )

            mydata.change.p = rbind(mydata.change.p, mydata.change.p.w)
            count = count + 1
        }

        mydata.change.p
    }) %>%
    rbindlist %>%
    mutate(
           GENOTYPE = factor(GENOTYPE, levels=genotype.set),
           index = factor(index, levels = c("speed_norm_1","walk_norm_1","stop_norm_1","stop_norm_2","groom_norm_1","groom_norm_2","HR_norm_1","HR_norm_2","HR.F.net_norm_1","HR.R.net_norm_1","Fratio_norm_1","HRV_norm_1","HRV_norm_2"))
    )

ggplot(mydata.change, aes(GENOTYPE, value, color=GENOTYPE, fill=GENOTYPE)) +
    labs(y='Change') +
    facet_wrap(.~index, nrow=2, scale='free_y') +
    theme_classic() +
    theme(legend.position="None", text=element_text(size=20), axis.text.x = element_text(angle = 30, hjust=1)) +
    geom_hline(yintercept=0, lty=2) +
    scale_color_manual(values=genotype.colors) +
    scale_fill_manual(values=genotype.colors) +
    geom_boxplot(alpha=.3, outlier.shape=NA, lwd=0.7) +
    geom_dotplot(binaxis = "y", stackdir = "center", dotsize=.75)
ggsave(paste0(path2plot,'change.png'), height=10, width=20, dpi=300)


### stat
# nsize
summary(as.factor(mydata.change$GENOTYPE[mydata.change$index==unique(mydata.change$index)[1]])) %>%
    as.data.frame %>%
    write.csv(paste0(path2plot, 'nsize.csv'), row.names=T)

# per genotype
mydata.change.shapiro = 
    mydata.change %>%
    group_by(GENOTYPE, index) %>%
    shapiro_test(value) %>%
    group_by(index) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj")

mydata.change.wilcox = 
    mydata.change %>%
    group_by(GENOTYPE, index) %>%
    wilcox_test(value ~ 1, mu = 0, detailed=T) %>%
    group_by(index) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj")

write.csv(mydata.change.shapiro, paste0(path2plot,'change_shapiro.csv'), row.names=F)
write.csv(mydata.change.wilcox, paste0(path2plot,'change_statistics_inGeno.csv'), row.names=F)


# between-genotype stat: pair-wise wilcoxon
mydata.change.vs = 
    mydata.change %>%
    group_by(index) %>%
    wilcox_test(value ~ GENOTYPE, detailed=T) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj") %>%
    as.data.frame

# between-genotype stat: pair-wise t-test 
mydata.change.vs = 
    mydata.change %>%
    group_by(index) %>%
    t_test(value ~ GENOTYPE, detailed=T) %>%
    adjust_pvalue(method = "bonferroni") %>%
    add_significance("p.adj") %>%
    as.data.frame

# between-genotype stat: ANOVA
mydata.change.vs.anova = 
    mydata.change %>%
    group_by(index) %>%
    anova_test(value ~ GENOTYPE) %>%
    as.data.frame

# between-genotype stat: Kruskal
mydata.change.vs.anova = 
    mydata.change %>%
    group_by(index) %>%
    kruskal_test(value ~ GENOTYPE) %>%
    add_significance("p")

# between-genotype stat: TukeyHSD
mydata.change.vs = 
    mydata.change %>%
    group_by(index) %>%
    tukey_hsd(value ~ GENOTYPE, detailed=T) %>%
    add_significance("p.adj")


# between-genotype stat: Dunn
ctrl = 'CS20mL'
index.set = unique(mydata.change$index)
mydata.change.vs =
    lapply(1:length(index.set), function(i){
        nparcomp::nparcomp(value ~ GENOTYPE, data=subset(mydata.change, index==index.set[i]), asy.method='mult.t', type='Dunnett', control=ctrl, info=F)$Analysis %>%
        as.data.frame %>%
        mutate(index=index.set[i]) %>%
        relocate(index, .before =1) %>%
        add_significance("p.Value")
    }) %>% bind_rows

# between-genotype stat: Dunnett
ctrl = 'CS20mL'
index.set = unique(mydata.change$index)
mydata.change.vs =
    lapply(1:length(index.set), function(i){
        with(data=subset(mydata.change, index==index.set[i]), DunnettTest(value, GENOTYPE, control=ctrl))[[1]] %>%
        as.data.frame %>%
        add_rownames(var="comparison") %>%
        mutate(index=index.set[i]) %>%
        relocate(index, .before =1) %>%
        relocate(comparison, .before =2) %>% 
        add_significance("pval")
    }) %>% bind_rows

# save
write.csv(mydata.change.vs, paste0(path2plot,'change_statistics_betweenGeno.csv'), row.names=F)
write.csv(mydata.change.vs.anova, paste0(path2plot,'change_statistics_betweenGeno_anova.csv'), row.names=F)

# within- & between- genotype stat: lm
index.set = unique(mydata.change$index)
lapply(1:length(index.set), function(i){
    mydata.change.i = subset(mydata.change, index==index.set[i])
        tryCatch(
            lm(value ~ GENOTYPE, data=mydata.change.i) %>%
                summary %>%
                {.[["coefficients"]]} %>% 
                as.data.frame %>%
                add_significance("Pr(>|t|)", output.col="signif") %>%
                mutate(index=index.set[i]) %>%
                tibble::rownames_to_column(var="predictor"),
            error = function(e){print(paste0("error! i=",i)); return(NULL)}
        )
}) %>%
    rbindlist %>%
    fwrite(paste0(path2plot, "change_statistics_lm.csv"), row.names=F)
