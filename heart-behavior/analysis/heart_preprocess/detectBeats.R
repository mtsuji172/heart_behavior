#!/usr/bin/Rscript
overwrite = T

####################################
# load libraries
####################################
library(stringr)
library(DescTools)
library(rjson)
library(zoo)
library(data.table)

root_heart = commandArgs(trailingOnly = TRUE)
root = root_heart %>% strsplit('/') %>% unlist %>% head(-1) %>% paste(collapse='/') %>% {paste0(., '/')}

jsondata = fromJSON(file='../../params/general.json')
for(k in 1:length(jsondata))
    assign(names(jsondata[k]), jsondata[[k]], envir=.GlobalEnv)

source(paste0(root, 'params.R'))
source('../../params/general.R')
source('./params.R')


####################################
# functions
####################################
get_peaks = function(myvector){
    peaks = 
        sapply(1:(length(myvector)-shrink2expand_lag), function(k){
            ifelse((myvector[k] < -.1) & any(myvector[(k+1):(k+shrink2expand_lag)] > .1), 1, 0)
        })
    peaks = c(peaks, rep(0, shrink2expand_lag))

    # remove "peak" detections with unrealistically small intervals
    peaks.1 = which(peaks==1)
    for(p in 1:(length(peaks.1)-1)){
        if(peaks.1[p+1] - peaks.1[p] < P2Pinterval_thresh){
            peaks[peaks.1[p]] = 0
        }
    }

    # out
    return(peaks)
}

getHRV = function(peakvec){
    which(peakvec==1) %>% diff %>% sd
}

####################################
# main
####################################

# prep dirs
path2files = paste0(root_heart, 'track/')
path2save = paste0(root_heart, 'beats/')
dir.create(path2save, showWarnings=F, recursive=T)

# list files
myfiles = list.files(path2files, pattern='.csv$')

# if outfile already exists, skip
if(!overwrite){
    myfiles.select = 
        lapply(1:length(myfiles), function(f){
            if(!file.exists(paste0(path2save, myfiles[f]))){
                myfiles[f]
            }
         }) %>% c %>% unlist
    myfiles = myfiles.select
    rm(myfiles.select)
}
print(myfiles)

# loop over files
lapply(1:length(myfiles), function(f){
           print(f)
    # get metadata
    metadata_nopath = myfiles[f] %>% {gsub('.csv','.json',.)}
    metadata = rjson::fromJSON(file=paste0(root, 'metadata/', metadata_nopath)) %>% as.data.frame
    metadata$uniq = with(metadata, paste(DATE, GENOTYPE, ID, sep='_'))
    
    # read file
    mydata = fread(paste0(path2files, myfiles[f]), header=T)
    colnames(mydata)[1] = 'frame'

    # in some rare occasions, tracking registers Inf or NA as expansion index -> remove and interpolate
    badrows = which(!is.finite(mydata$expansion))
    if(length(badrows) > 0){
        print(paste0('WARNING: NaNs found in ', myfiles[f]))
        mydata$expansion[badrows] = NA
        mydata$expansion = zoo::na.approx(mydata$expansion, na.rm=F)
    }
    mydata = mydata[!is.na(mydata$expansion),] # leading/ trailing NAs remain in expansion -> remove

    # normalize expansion
    mydata$expansion.raw = mydata$expansion
    mydata$expansion[mydata$expansion<0] = mydata$expansion[mydata$expansion<0] / sd(mydata$expansion[mydata$expansion<0])
    mydata$expansion[mydata$expansion>0] = mydata$expansion[mydata$expansion>0] / sd(mydata$expansion[mydata$expansion>0])

    # estimate cardiac volume
    diameter.raw = cumsum(mydata$expansion)
    diameter.detrend = dplR::pass.filt(diameter.raw, W=1/100, type='high', method='Butterworth') # detection is biased to contraction, due to threshold
    diameter.min = min(diameter.detrend)
    diameter.max = max(diameter.detrend)
    diameter.norm = (diameter.detrend - diameter.min) / (diameter.max - diameter.min) # diamter = [0,1]
    volume.raw = diameter.norm^2
    volume.min = min(volume.raw)
    volume.max = max(volume.raw)
    volume.norm = (volume.raw - volume.min) / (volume.max - volume.min)

    # beat detection
    peak = get_peaks(mydata$expansion)
    mydata = cbind(mydata, time = mydata$frame / fps, metadata, peak, volume=volume.norm)

    # calculate dVolume
    mydata$dVolume = c(NA, diff(mydata$volume))
 
    # calculate HRV in rolling windows (of 2s)
    mydata$HRV = rollapply(mydata$peak, width = fps*2, FUN = getHRV, align = "right", fill=NA)
 
    # assign trial numbers
    trial = rep(NA, nrow(mydata))
    for(i in 1:length(puff_onset_frame)){
        trial[max((puff_onset_frame[i]-45*fps),0):min((puff_onset_frame[i]+45*fps), nrow(mydata))] = i
    }
    mydata$trial = trial
    mydata$uniq_trial = with(mydata, paste(uniq, trial, sep='_'))
 
    # assign frames relative to puff onset
    trial.set = unique(mydata$trial) %>% na.omit
    trial = mydata$trial
    trial[is.na(trial)] = -1 #NA produces error in later steps
    frame.rel = mydata$frame 
    frame.rel[trial==-1] = NA
    for(h in 1:length(trial.set)){
        frame.rel[trial==trial.set[h]] = frame.rel[trial==trial.set[h]] - puff_onset_frame[h]
    }
    mydata$frame.rel = frame.rel
    mydata$time.rel = frame.rel / fps

    # save
    write.csv(mydata, paste0(path2save, myfiles[f]), row.names=F)
})

