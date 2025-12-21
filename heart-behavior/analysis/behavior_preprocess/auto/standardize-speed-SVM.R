library(rjson)
library(parallel)
library(doParallel)
library(DescTools)
library(data.table)

jsondata = fromJSON(file='../../params/general.json')
for(k in 1:length(jsondata))
    assign(names(jsondata[k]), jsondata[[k]], envir=.GlobalEnv)

root_behavior = commandArgs(trailingOnly = TRUE)
root = gsub('behavior/','',root_behavior)
source(paste0(root, 'params.R'))
source('../../params/general.R')
source('./params.R')
source('./functions.R')
svmfit = readRDS(paste0(path2svmmodel, 'svmfit.rds'))


###########################################
# standardize each fly
###########################################

print("standardizing flies...")

# list up files
file.set = list.files(path=path2prediction, pattern='.csv$')

# if already processed, omit
file.set =
    sapply(1:length(file.set), function(f){
        if(!file.exists(paste0(path2standard, file.set[f])))
            file.set[f]
    }) %>% unlist
if(length(file.set)>0){
    lapply(1:length(file.set), function(f){
        print(f)
               
        # read file
        mydata = fread(paste0(path2prediction, file.set[f]))

        # flip y
        mydata$y = video.dim[2] - mydata$y

        # standardize
        mydata = standardize(mydata)

        # save
        write.csv(mydata, paste0(path2standard, file.set[f]), row.names=F)
    })
}


###########################################
# calculate speed
###########################################

print("calculating node speed...")

# list up files
file.set = list.files(path=path2standard, pattern='.csv$')

# if already processed, omit
file.set =
    sapply(1:length(file.set), function(f){
        if(!file.exists(paste0(path2speed, file.set[f])))
            file.set[f]
    }) %>% unlist

if(length(file.set)>0){
    lapply(1:length(file.set), function(f){
        print(f)

        # read file
        mydata =
            fread(paste0(path2standard, file.set[f])) %>%
            subset(node%ni%c('head-thorax-joint','thorax-abs-joint'))

        # calc speed
        mydata.speed = 
            mydata %>%
            group_by(node) %>%
            reframe(t = head(t, -mylag), dx = diff(x, lag=mylag), dy = diff(y, lag=mylag)) %>%
            reframe(t=t, node=node, speed = sqrt(dx^2 + dy^2))

        # save
        write.csv(mydata.speed, paste0(path2speed, file.set[f]), row.names=F)
    })
}


###########################################
# apply SVM
###########################################

print("predicting pose...")

file.set = intersect(
                     list.files(path=path2standard, pattern='.csv$', recursive=F),
                     list.files(path=path2speed, pattern='.csv$', recursive=F)
                     )

# if output already exists, skip
file.set.trim =
    sapply(1:length(file.set), function(f){
        if(!file.exists(paste0(path2svmout, file.set[f]))){
            file.set[f]
        }
     }) %>% unlist
file.set = file.set.trim

if(length(file.set)>0){
    cl = makeCluster(ncores)
    registerDoParallel(cl)
    pose_data = 
        foreach(f = 1:length(file.set), .export=ls(globalenv()), .packages=c('dplyr','e1071')) %dopar%{apply_svm(file.set[f])}
    stopCluster(cl)
}
