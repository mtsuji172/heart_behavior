##############################
# params
##############################
num = 100


##############################
#  compare raw and standardized flies
##############################

rawfile.set = list.files(path=path2prediction, pattern='.csv$')

mydata.nocast.raw =
     lapply(1:length(rawfile.set), function(k){
       # read file
       mydata.k = fread(paste0(path2prediction, file.set[k]))

       # randomly pick frames
       which2pick = sample(1:nrow(mydata.k), num)
       mydata.k = mydata.k[which2pick,]

       # out
       mydata.k$fly = file.set[k] %>% strsplit('/') %>% unlist %>% {gsub('.csv','',.)}
       mydata.k
     }) %>% bind_rows
ggplot(mydata.nocast.raw, aes(x,y,color=as.factor(node))) +
    facet_wrap(. ~ fly) +
    theme_classic() +
    scale_color_manual(values=colpalette) +
    scale_y_reverse() +
    geom_hline(yintercept=0, lty=2) +
    geom_vline(xintercept=0, lty=2) +
    geom_point(alpha=.3, size=2)
ggsave(paste0(path2plot, 'flies_raw.png'), height=10, width=15)


file.set = list.files(path=path2standard, pattern='.csv$')

mydata.nocast =
     lapply(1:length(file.set), function(k){
       # read file
       mydata.k = fread(paste0(path2standard, file.set[k]))

       # randomly pick frames
       which2pick = sample(1:nrow(mydata.k), num)
       mydata.k = mydata.k[which2pick,]

       # out
       mydata.k$fly = file.set[k] %>% strsplit('/') %>% unlist %>% {gsub('.csv','',.)}
       mydata.k
     }) %>% bind_rows
ggplot(mydata.nocast, aes(x,y,color=as.factor(node))) +
    facet_wrap(. ~ fly) +
    theme_classic() +
    scale_color_manual(values=colpalette) +
    geom_hline(yintercept=0, lty=2) +
    geom_vline(xintercept=0, lty=2) +
    geom_point(alpha=.3, size=2)
ggsave(paste0(path2plot, 'flies_preprocessed.png'), height=10, width=15)
