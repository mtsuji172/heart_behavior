library(data.table)
library(dplyr)
library(ggplot2)

# params
root = './data/FBLAL.Kir/'
filename = 'count.csv'
path2plot = paste0(root,'plot/')
dir.create(path2plot, showWarnings=F)

# read data
mydata = fread(paste0(root,filename)) %>% 
    mutate(uniq=paste(GENOTYPE,PD,BATCH,sep='_'), COLOR=factor(COLOR, levels=c("blue","purple","red","none"))) %>%
    as.data.frame
mydata$GENOTYPE = factor(mydata$GENOTYPE, levels=c("Kir","FBLAL.Kir"))

# plot
ggplot(mydata, aes(COLOR,NUM, color=CONTENT)) +
    theme_classic() +
    facet_grid(GENOTYPE~PD) +
    scale_color_manual(values=c("none"="gray","sucrose"="red","yeast"="blue","sucrose+yeast"="magenta")) +
    geom_line(aes(group=uniq),color='gray') +
    geom_boxplot(alpha=0, outlier.shape=NA) +
    geom_dotplot(binaxis = "y", stackdir = "center", alpha=.4, dotsize=.5)
ggsave(paste0(path2plot,"raw_count.png"),height=5,width=6,dpi=300)

# calc preference index
preference =
    mydata %>%
    group_by(GENOTYPE,PD,BATCH) %>%
    reframe(index = (NUM[COLOR=="blue"] - NUM[COLOR=="red"]) / sum(NUM[COLOR!="none"])) %>%
    mutate(PD = as.factor(PD), GENOTYPE=as.factor(GENOTYPE))

ggplot(preference, aes(PD,index)) +
    theme_classic() +
    facet_grid(.~GENOTYPE) +
    ylim(c(-1,1)) +
    geom_hline(yintercept=c(-1,0,1)) +
    geom_boxplot(outlier.shape=NA, color='black', lwd=1) +
    geom_dotplot(binaxis = "y", stackdir = "center", dotsize=.7)
ggsave(paste0(path2plot,"preferenceindex.png"),height=5,width=3.5,dpi=300)


# statistics
lm(index ~ PD * GENOTYPE, data = preference) %>%
    summary %>%
    capture.output %>%
    cat(file=paste0(path2plot, "preference-vs-PD.txt"),sep="\n",append=T)
