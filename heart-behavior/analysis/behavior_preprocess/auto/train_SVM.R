library(e1071)
library(dplyr)
library(ggplot2)
library(rjson)
library(data.table)

jsondata = fromJSON(file='../../params/general.json')
for(k in 1:length(jsondata))
    assign(names(jsondata[k]), jsondata[[k]], envir=.GlobalEnv)

source('../../params/Nishizuka_stress_puff_200mLmin.R')
source('../../params/general.R')
source('./functions.R')
source('./params.R')

##############################
# read data 
##############################

# If train to detect hierarchical clusters...
train_data = fread(paste0(path2svmmodel, 'data4SVMtraining.csv')) %>% select(-c('t','fly'))


# if train to detect manual labels...
file.set = list.files(path2label)
train_data = 
    lapply(1:length(file.set), function(f){

        # read manual label
        mydata.manual = fread(paste0(path2label, file.set[f])) %>% 
            subset(mistrack==0) %>%
            select(c('frame','label'))
        colnames(mydata.manual) = c('t', 'cluster')
        mydata.manual = subset(mydata.manual, cluster!="")
        
        # read SLEAP track (coordiates and speed of each node)
        mydata.standard = fread(paste0(path2standard, file.set[f]))
        mydata.standard.dcast = dcast(mydata.standard)
        mydata.speed = fread(paste0(path2speed, file.set[f]))

        # merge
        mydata.merge = merge(mydata.standard.dcast, mydata.speed, by='t')
        mydata.merge = merge(mydata.merge, mydata.manual, by='t') %>% select(-'t')

        # out
        mydata.merge

    }) %>% bind_rows


###############################
# train support vector machine 
###############################
# find the best model
train_data$cluster = as.factor(train_data$cluster)
tuned = tune.svm(cluster~., data = train_data, gamma = 10^-2, cost = 10^2, tunecontrol=tune.control(cross=10))
tuned$performances
svmfit = tuned$best.model
prediction = predict(svmfit)
conf.mat = table(train_data$cluster, prediction)
print(paste0('accuracy: ', sum(train_data$cluster==prediction) / length(prediction)))
write.csv(conf.mat, paste0(path2svmmodel, 'conf.mat.csv'))
saveRDS(svmfit, file = paste0(path2svmmodel, 'svmfit.rds'))
