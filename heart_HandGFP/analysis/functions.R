
gen_dPixels = function(root, overwrite=F){
    # prep dirs
    path2files = paste0(root, 'Pixels/')
    path2save = paste0(root, 'dPixels/')
    dir.create(path2save, showWarnings=F, recursive=T)

    # list files
    myfiles = list.files(path2files, pattern='.csv')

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

    # if no file to process, exit
    stopifnot(length(myfiles) > 0)

    # loop over files in parallel
    cl = makeCluster(ncores)
    registerDoParallel(cl)
    foreach(f=1:length(myfiles),
                        .combine=rbind,
                        .export = ls(globalenv()),
                        .packages=c('dplyr', 'reshape2')) %dopar%{
        # read file
        myfile = myfiles[f]
        mydata = read.csv(paste0(path2files, myfile), header=T)
        mydata = mydata[,-1]

        # calculate dFrames
        mydata.diff = apply(mydata, 2, diff) %>% as.data.frame

        # save
        write.csv(mydata.diff, paste0(path2save, myfiles[f]), row.names=F)
    }
    stopCluster(cl)
}

get_peaks = function(myvector, peak_thresh){
    peaks = 
        lapply(1:(length(myvector)-1), function(k){
            # if systole ends at k...
            if((myvector[k] < 0) & (myvector[k+1] > 0)){

                # get the systole frames
                systole = NULL
                for(i in 0:(k-1)){
                    myvector.i = myvector[(k-i)]
                    if(myvector.i < 0){
                        systole = c(systole, myvector.i)
                    } else{
                        break()
                    }
                }

                # get the diastole frames
                diastole = NULL
                for(i in (k+1):length(myvector)){
                    myvector.i = myvector[i]
                    if(myvector.i > 0){
                        diastole = c(diastole, myvector.i)
                    } else{
                        break()
                    }
                }

                # get the amplitude of the beat
                amp = c(systole, diastole) %>% abs %>% sum

                # get the verdict
                ifelse(amp > peak_thresh, 1, 0)
            } else{
                0
            }
         }) %>% c %>% unlist
    peaks = c(peaks, 0)

    return(peaks)
}


detectBeats = function(root, overwrite=F){
    # prep dirs
    path2files = paste0(root, 'dPixels/')
    path2save = paste0(root, 'dPixels_distance/')
    dir.create(path2save, showWarnings=F, recursive=T)

    # list files (only trials 0 and 1)
    myfiles = list.files(path2files, pattern='.csv')
    if(any(grep('TRIAL2',myfiles))){
        myfiles = myfiles[-grep('TRIAL2',myfiles)]
    }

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

    # loop over files in parallel
    cl = makeCluster(ncores)
    registerDoParallel(cl)
    foreach(f=1:length(myfiles),
                        .export = ls(globalenv()),
                        .packages=c('dplyr', 'reshape2')) %dopar%{
        # get metadata
        metadata_nopath = myfiles[f] %>% {gsub('.csv','.json',.)}
        metadata = rjson::fromJSON(file=paste0(root, 'metadata/', metadata_nopath)) %>% as.data.frame
        metadata$uniq_trial = with(metadata, paste(DATE, GENOTYPE, ID, TRIAL, sep='_'))
        metadata$uniq_fly = with(metadata, paste(DATE, GENOTYPE, ID, sep='_'))
        
        # read file
        mydata = read.csv(paste0(path2files, myfiles[f]), header=T)

        # calculate the change in typical y distance between current and previous frames
        yDistance.diff = apply(mydata, 1, get_yDistance_row)

        # if yDistance.diff contains NA (can happpen when the frame momentarily becomes super dark and thus the total number of pixels.posi or pixels.nega can become smaller than 2, which then makes it impossible to calculate SD of y coordinates.)
        if(any(is.na(yDistance.diff))){
            NApos = which(is.na(yDistance.diff))
            yDistance.diff = zoo::na.approx(yDistance.diff)
            # if NA in head or tail, na.approx just deletes it -> fill with NA again
            if(1 %in% NApos){
                yDistance.diff = c(NA, yDistance.diff)
            }
            if(length(yDistance.diff) %in% NApos){
                yDistance.diff = c(yDistance.diff, NA)
            }
        }

        # transform yDistance.diff into z-score
        yDistance.diff = (yDistance.diff - mean(yDistance.diff)) / sd(yDistance.diff)

        # beat detection
        contraction.peak = get_peaks(yDistance.diff, peak_thresh)

        # save
        out = cbind(frame = 2:(length(yDistance.diff)+1), 
                    time = trialduration / (metadata$fnum-2) * (0:(metadata$fnum-3)), # the last frame of each video is removed, as the last frame is often only a partial image
                    metadata, 
                    yDistance.diff,
                    contraction.peak
                )
        write.csv(out, paste0(path2save, myfiles[f]), row.names=F)
    }
    stopCluster(cl)
}

get_timecourse = function(mydata.dist){

    # bin time (1s bin)
    mydata.dist$time = mydata.dist$time %/% 1 + 1

    # calc HR
    uniq_fly.set = unique(mydata.dist$uniq_fly)
    cl = makeCluster(ncores)
    registerDoParallel(cl)
    mydata.HR =
        foreach(f=1:length(uniq_fly.set),
                .combine=rbind,
                .export = ls(globalenv()),
                .packages=c('dplyr', 'reshape2')) %dopar%{
            subdata.fly = subset(mydata.dist, uniq_fly == uniq_fly.set[f])
            ntrials = length(unique(subdata.fly$uniq_trial))
            HR_base = 
                sum(subset(subdata.fly, time>30 & time<60)$contraction.peak == 1) / 30 / ntrials

            out.fly =
                subdata.fly %>%
                group_by(time) %>%
                reframe(GENOTYPE=GENOTYPE[1], DPE=DPE[1], uniq_fly=uniq_fly[1], HR=sum(contraction.peak==1) / ntrials) %>%
                mutate(HR.norm = HR / HR_base)
            
            # return
            out.fly
         }

    return(mydata.HR)
}
