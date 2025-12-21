loadData_manual = function(mydir, mintime, maxtime){

    ### manual label
    myfiles = list.files(path=mydir, pattern='*.csv') %>%
                {paste0(mydir, .)} %>%
                unlist
    mydata.dist.manual = 
        lapply(1:length(myfiles), function(k){
           # read file
           out = read.csv(myfiles[k])
           colnames(out)[colnames(out)=='X'] = 'frame'
           colnames(out)[colnames(out)=='peak'] = 'peak.manual'
           fps = max(out$frame) / trialduration
           out$time = out$frame / fps
           out = subset(out, time>=mintime & time<maxtime)
           out$frame = out$frame + 1
           out$uniq_trial = with(out, paste(DATE, ID, TRIAL, sep='_'))

           # output
           out = subset(out, select=c(frame, time, uniq_trial, peak.manual))
           out
        }) %>% bind_rows

    return(mydata.dist.manual)
}

loadData_dPixels_distance = function(mydir, mintime, maxtime){
    ### dImage_distance ###
    myfiles = list.files(path=mydir, pattern='*.csv') %>%
                {paste0(mydir, .)} %>%
                unlist
    mydata.dist.dPixels_distance = 
        lapply(1:length(myfiles), function(k){
           # read file
           out = read.csv(myfiles[k])
           colnames(out)[colnames(out)=='contraction.peak'] = 'peak.dPixels_distance'
           out = subset(out, time>=mintime & time<maxtime)

           # output
           out = subset(out, select=c(frame, time, uniq_trial, peak.dPixels_distance))
           out
        }) %>% bind_rows

    return(mydata.dist.dPixels_distance)
}


get_windowave_trial = function(mydata.dist.merge, timewindow){
    uniq_trial.set = unique(mydata.dist.merge$uniq_trial)
    cl = makeCluster(ncores)
    registerDoParallel(cl)
    mydata.HR =
        foreach(f=1:length(uniq_trial.set),
                .combine=rbind,
                .export = ls(globalenv()),
                .packages=c('dplyr', 'reshape2')) %dopar%{
           # get subdata
           subdata = subset(mydata.dist.merge, uniq_trial==uniq_trial.set[f] & time>=timewindow[1] & time<timewindow[2], select=-c(frame, time))

           # calculate
           out =
               data.frame(
                          uniq_trial = uniq_trial.set[f],
                          apply(subdata[,-1],2,function(x){
                                    sum(x==1) / diff(timewindow)
                               }) %>% as.data.frame %>% t
                          )
           # return
           out
         }

    return(na.omit(mydata.HR))
}

