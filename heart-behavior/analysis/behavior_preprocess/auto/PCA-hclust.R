##############################
# params 
##############################
num = 20 # <- randomly choose ~1/20 time points (Berman et al., 2014)

##############################
#  read data
##############################

# read all csv files (omit NA rows on the way)
file.set = list.files(path=path2speed, pattern='.csv$')

mydata =
     lapply(1:length(file.set), function(f){

       # read file
       mydata.f = fread(paste0(path2speed, file.set[f])) %>% na.omit
       
       # pick frames
       which2pick = sample(1:nrow(mydata.f), nrow(mydata.f)%/%num)
       mydata.f = mydata.f[which2pick,]

       # out
       data.frame(fly = file.set[f] %>% strsplit('/') %>% unlist %>% {gsub('.csv','',.)}, mydata.f)
     }) %>% bind_rows

###############################
# PCA -> hclust -> feed as training set for SVM to classify future data
###############################

### if w/o labeling...
# PCA
pca_res = prcomp(select(mydata, -c('t','fly')), scale=T)
pca_res_df = pca_res$x %>% as.data.frame
pca_res_df$fly = mydata$fly


### hclust
# Dissimilarity matrix
d <- dist(pca_res_df[,1:5], method = "euclidean")

# Hierarchical clustering using Complete Linkage
hc1 <- hclust(d, method = "ward.D")

# Plot the obtained dendrogram
#png(paste0(path2plot, 'hc1.png'))
#plot(hc1, cex = 0.6, hang = -1)
#dev.off()

# get clusters
clusters = cutree(hc1, k=15)
pca_res_df$cluster = clusters
mydata$cluster = clusters

# save data (with cluster info) for SVM training
write.csv(mydata, paste0(path2svmmodel, 'data4SVMtraining.csv'), row.names=F)



### plot poses corresponding to each cluster

## read standardized csv files
file.set = list.files(path=path2standard, pattern='.csv$')
mydata.abscoord =
     lapply(1:length(file.set), function(k){
       # read file
       mydata.k = fread(paste0(path2standard, file.set[k]))
       mydata.k = subset(mydata.k, node%ni%c('head-thorax-joint','thorax-abs-joint'))

       # dcast
       mydata.k.dcast = dcast(mydata.k)
       mydata.k.dcast$fly = file.set[k] %>% {gsub('.csv','',.)}
       
       # out
       mydata.k.dcast
     }) %>% bind_rows

# set key for merge
mydata$fly_t = with(mydata, paste(fly, t, sep='_'))
mydata.abscoord$fly_t = with(mydata.abscoord, paste(fly, t, sep='_'))

# combine with current coordinates
mydata.integrated = merge(select(mydata.abscoord, -c('t','fly')), select(mydata, -c('t','fly')))

# cleanup
mydata = mydata %>% select(-'fly_t')
mydata.abscoord = mydata.abscoord %>% select(-'fly_t')
mydata.integrated = mydata.integrated %>% select(-'fly_t')


#
node.set = colnames(mydata.integrated) %>% tail(12) %>% head(-1)
cluster.set = unique(mydata.integrated$cluster)
mydata.integrated.ave =
    lapply(1:length(cluster.set), function(f){
        subdata = subset(mydata.integrated, cluster==cluster.set[f])
        mycolnames = colnames(subdata)
        lapply(1:length(node.set), function(n){
            cols.n = grep(node.set[n], mycolnames)
            subdata.n = data.frame(cluster=cluster.set[f], node=node.set[n], subdata[, cols.n])
            colnames(subdata.n) = c('cluster', 'node', 'x', 'y', 'speed')
            out = subdata.n[1,]
            out$x = mean(subdata.n$x, na.rm=T)
            out$y = mean(subdata.n$y, na.rm=T)
            out$speed = mean(subdata.n$speed, na.rm=T)
            out
        }) %>% bind_rows
    }) %>% bind_rows

mydata.integrated.ave$node.simple = 
    lapply(1:nrow(mydata.integrated.ave), function(k){
               mydata.integrated.ave$node[k] %>% strsplit('_') %>% unlist %>% tail(1)
    }) %>%c %>% unlist

ggplot(mydata.integrated.ave, aes(x,y, color=node, size=speed)) +
    theme_classic() +
    facet_wrap(.~cluster) +
    scale_color_manual(values=colpalette) +
    scale_size(range = c(0, 25)) +
    geom_text(aes(label=node.simple), size=3, hjust=2, vjust=2) +
    geom_point()
ggsave(paste0(path2plot, 'clusterwisePose.png'), height=10, width=18, dpi=300)
