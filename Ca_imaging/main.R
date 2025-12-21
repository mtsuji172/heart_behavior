##############################
# load libaries
##############################
{
library(DescTools)
library(data.table)
library(tibble)
library(rstatix)
source('init.R')
source('init_b-b-p-b-b-p-b-b.R')
source('basic.R')
}

##################################
# params 
##################################
outdir = '/media/masato/CaImaging_5/PPM1202jGCaMP7s/export/'
dir.create(outdir, showWarnings=F)
mycolors = c('PPM1202jGCaMP7s'='black')

##################################
# basic calc for one dir
##################################
# calc and save
batchcalc(gsub('export/','', outdir))

# list dirs
mydirs = 
    list.dirs(path=gsub('export/','', outdir), recursive=FALSE) %>%
    {str_subset(., "ID")} %>%
    {gsub('//','/',.)}

# load result
mydata.bin = 
    lapply(1:length(mydirs), function(k){
        fread(paste0(mydirs[k], '/mydata.bin.csv')) %>%
            subset(time < 40)
    }) %>% bind_rows

mydata.bin$ml = NA
mydata.bin$ml[grep("l", mydata.bin$LR)] = "l"
mydata.bin$ml[grep("m", mydata.bin$LR)] = "m"
mydata.bin =
    mydata.bin %>%
    mutate(LR = gsub("l","",LR)) %>%
    mutate(LR = gsub("m","",LR))

mydata = 
    lapply(1:length(mydirs), function(k){
        fread(paste0(mydirs[k], '/mydata.csv')) %>%
            subset(time < 40)
    }) %>% bind_rows


##################################
# heatmap sorted by peak timing
##################################
mydata.matrix = 
    mydata.bin %>%
    select(c('time', 'cell', 'intensity')) %>%
    na.omit %>%
    {dcast(., formula=cell~time, value.var='intensity')} %>%
    column_to_rownames(var='cell') %>%
    as.matrix
maxtiming = apply(mydata.matrix, 1, findmax)
mydata.matrix = mydata.matrix[order(maxtiming),]
png(paste0(outdir,'heatmap.png'), height=5, width=6, units='in', res=300)
heatmap.2(mydata.matrix, scale='row', col=jet.colors, trace='none', density.info='none', dendrogram='none', Rowv=F, Colv=F)
dev.off()

##################################
# mean intensity along time
##################################
ggplot(mydata, aes(time, intensity)) +
    labs(x='', y='') +
    theme_classic() + theme(text=element_text(size=12)) +
    facet_wrap(cell ~ ., nrow=5) +
    geom_line(lwd=.05)
ggsave(paste0(outdir,'cell_wise.png'), height=10, width=15, dpi=300)

puffwindow2 = data.frame(y1 = -Inf, y2 = Inf, x1 = puff_start_frames/fps, x2 = puff_end_frames/fps, mycol='puff') %>% subset(x1 < 40)
ggplot(mydata.bin, aes(time, intensity_rel, color=GENOTYPE, fill=GENOTYPE)) +
    labs(x='', y='') +
    theme_classic() + theme(text=element_text(size=25)) +
    geom_hline(yintercept = 0) +
    geom_rect(data=puffwindow2, mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.2, fill='red') + 
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_smooth(stat='summary', fun.data=mean_cl_boot, se=T)
ggsave(paste0(outdir,'mydata.bin2.png'), height=10, width=12, dpi=300)


ggplot(mydata.bin %>% subset(time.rel>-10 & time.rel<20), aes(time.rel, intensity_rel, color=GENOTYPE, fill=GENOTYPE)) +
    labs(x='', y='') +
#    facet_wrap(ID~., scale='free') +
    theme_classic() + theme(text=element_text(size=25), legend.position='None') +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_hline(yintercept = 0) +
    geom_rect(data=data.frame(y1=-Inf, y2=Inf, x1=0, x2=10), mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.2, fill='red') + 
    geom_smooth(stat='summary', fun.data=mean_cl_boot, se=T, lwd=2)
ggsave(paste0(outdir,'mydata.bin.rel.png'), height=10, width=12, dpi=300)



##################################
# change
##################################
tmin = 0
tmax = 10

change = 
    mydata.bin %>%
    subset(time.rel>=tmin & time.rel<tmax) %>%
    group_by(phase,ID) %>%
    reframe(GENOTYPE=GENOTYPE[1], intensity_rel=mean(intensity_rel, na.rm=T))

ggplot(change, aes(GENOTYPE, intensity_rel, color=GENOTYPE, fill=GENOTYPE)) + 
    theme_classic() +
    theme(text = element_text(size=20), axis.text.x = element_text(angle = 30, vjust = 1, hjust=1), legend.position='None') +
    scale_color_manual(values=mycolors) +
    scale_fill_manual(values=mycolors) +
    geom_hline(yintercept=0) + 
    geom_boxplot(alpha=.2, outlier.shape=NA, lwd=.25, fatten=5) +
    geom_dotplot(binaxis = "y", stackdir = "center", dotsize=.8, position='dodge', alpha=.5)
ggsave(paste0(outdir,'change_',tmin,'-',tmax,'s.png'), height=4, width=2, dpi=300)


# stat (genotype-wise)
change %>%
group_by(GENOTYPE) %>%
shapiro_test(intensity_rel) %>%
add_significance() %>%
fwrite(paste0(outdir, "shapiro_per_genotype_",tmin,"-",tmax,"s.csv"), row.names=F)

change %>%
group_by(GENOTYPE) %>%
t_test(intensity_rel ~ 1) %>%
add_significance() %>%
fwrite(paste0(outdir, "stat_per_genotype_",tmin,"-",tmax,"s.csv"), row.names=F)

# stat (vs genotype)
change %>%
wilcox_test(intensity_rel ~ GENOTYPE) %>%
add_significance() %>%
fwrite(paste0(outdir, "stat_vs_genotype_",tmin,"-",tmax,"s.csv"), row.names=F)


##################################
# medial vs lateral
##################################
ggplot(mydata.bin %>% subset(ml %in% c('l','m')), aes(time, intensity_rel, color=ml, fill=ml)) +
    labs(x='', y='') +
    theme_classic() + theme(text=element_text(size=25)) +
    geom_hline(yintercept = 0) +
    geom_rect(data=puffwindow, mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.2, fill='red') + 
    scale_color_manual(values=c('l'='blue', 'm'='red')) +
    scale_fill_manual(values=c('l'='blue', 'm'='red')) +
    geom_smooth(stat='summary', fun.data=mean_cl_boot, se=T)
ggsave(paste0(outdir,'mydata.bin_ml.png'), height=5, width=20, dpi=300)

ggplot(mydata.bin %>% subset(ml %in% c('l','m')), aes(time.rel, intensity_rel, color=ml, fill=ml)) +
    labs(x='', y='') +
    theme_classic() + theme(text=element_text(size=25)) +
    scale_color_manual(values=c('l'='blue', 'm'='red')) +
    scale_fill_manual(values=c('l'='blue', 'm'='red')) +
    geom_hline(yintercept = 0) +
    geom_rect(data=data.frame(y1=-Inf, y2=Inf, x1=0, x2=10), mapping=aes(NULL, NULL, xmin=x1, xmax=x2, ymin=y1, ymax=y2), color='white', alpha=.2, fill='red') + 
    geom_smooth(stat='summary', fun.data=mean_cl_boot, se=T)
ggsave(paste0(outdir,'mydata.bin.rel_ml.png'), height=10, width=15, dpi=300)

change_ml = 
    mydata.bin %>%
    subset(ml %in% c('l','m') & time.rel>=tmin & time.rel<tmax) %>%
    group_by(phase,cell) %>%
    reframe(GENOTYPE=GENOTYPE[1], ml=ml[1], intensity_rel=mean(intensity_rel, na.rm=T))

ggplot(change_ml, aes(ml, intensity_rel, color=ml, fill=ml)) + 
    theme_classic() +
    theme(text = element_text(size=20), axis.text.x = element_text(angle = 30, vjust = 1, hjust=1), legend.position='None') +
    scale_color_manual(values=c('l'='blue', 'm'='red')) +
    scale_fill_manual(values=c('l'='blue', 'm'='red')) +
    geom_hline(yintercept=0) + 
    geom_boxplot(alpha=.2, outlier.shape=NA, lwd=.25, fatten=5) +
    geom_dotplot(binaxis = "y", stackdir = "center", dotsize=.8, position='dodge', alpha=.5)
ggsave(paste0(outdir,'change_',tmin,'-',tmax,'s_ml.png'), height=4, width=3, dpi=300)

# stat
change_ml %>%
group_by(ml) %>%
shapiro_test(intensity_rel) %>%
add_significance() %>%
fwrite(paste0(outdir, "shapiro_per_genotype_",tmin,"-",tmax,"s_ml.csv"), row.names=F)

change_ml %>%
wilcox_test(intensity_rel ~ ml) %>%
add_significance() %>%
fwrite(paste0(outdir, "stat_vs_ml_",tmin,"-",tmax,"s_ml.csv"), row.names=F)
