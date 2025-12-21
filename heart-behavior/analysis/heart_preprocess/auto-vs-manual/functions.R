library(rjson)

loadData_manual = function(mydir, mintime=NA, maxtime=NA){

    ### manual label
    myfiles = list.files(path=mydir, pattern='*.csv$') %>%
                {paste0(mydir, .)} %>%
                unlist
    mydata.manual = 
        lapply(1:length(myfiles), function(k){
           # read file
           out = read.csv(myfiles[k])
           colnames(out)[colnames(out)=='X'] = 'frame'
           colnames(out)[colnames(out)=='peak'] = 'peak.manual'

           # read json
           myfile_split = myfiles[k] %>% strsplit('/') %>% unlist
           jsonfile = head(myfile_split, -4) %>% {paste(., collapse='/')} %>% {paste0(.,'/metadata/',tail(myfile_split, 1) %>% {gsub('.csv','.json',.)})}
           jsondata = fromJSON(file=jsonfile)

           # add info
           out$time = out$frame / fps
           if(!is.na(mintime)) out = subset(out, time>=mintime)
           if(!is.na(maxtime)) out = subset(out, time<maxtime)
           out$frame = out$frame + 1

           # output
           out
        }) %>% bind_rows

    return(mydata.manual)
}

loadData_auto = function(mydir, mintime, maxtime){
    ### dImage_distance ###
    myfiles = list.files(path=mydir, pattern='*.csv$') %>%
                {paste0(mydir, .)} %>%
                unlist
    mydata = 
        lapply(1:length(myfiles), function(k){
           # read file
           out = read.csv(myfiles[k])
           colnames(out)[colnames(out)=='peak'] = 'peak.auto'
           out = subset(out, time.rel>=mintime & time.rel<maxtime)

           # output
           out = subset(out, select=c(uniq, frame, time, time.rel, peak.auto))
           out
        }) %>% bind_rows

    return(mydata)
}
