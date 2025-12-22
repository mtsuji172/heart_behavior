findmax = function(x){
    return(which(x==max(x))[1])
}

batchcalc = function(mypath){
    # list dirs
    mydirs =
        paste0(list.dirs(path=mypath, recursive=FALSE), '') %>%
        {str_subset(., "ID")} %>%
        {gsub('//','/',.)}

    # load result
    print('loading results...')
    counter.all = length(mydirs)
    counter = 1
    for(mydir in mydirs){
        print("########################")
        print(paste0("processing ", mydir, " : ", counter, "/", counter.all))
        print("########################")

        ### normalize and add info
        mydata = try(fread(paste0(mydir,'/raw_traces.csv')) %>% as.data.frame, silent=F)
        if ("try-error" %in% class(mydata)){
            counter = counter + 1
            next
        }

        # correct time
        mydata$time = mydata$time/150*152

        # read manual annotation 
        annotation = fread(paste0(mydir,'/annotation.csv'), header=T)

        # omit "bad" cells (non-cell noise or neurites that were mistakenly recognized as cells by caiman program)
        bad_cells = subset(annotation, annotation == "bad")$cell
        mydata = mydata[,colnames(mydata) %ni% bad_cells]

        # melt
        mydata = reshape2::melt(mydata, id.vars=c('time'), variable.name='cell', value.name='intensity')
        mydata$LR = NA
        for(i in unique(mydata$cell))
            mydata$LR[mydata$cell == i] = subset(annotation, cell == i)$annotation
        
        # add info
        metadata = mydir %>% strsplit('/') %>% unlist %>% tail(1) %>% strsplit('_') %>% unlist
        DATE = metadata[1]
        GENOTYPE = metadata[grep('GENOTYPE', metadata)] %>% {gsub('GENOTYPE','',.)}
        ID = metadata[grep('ID', metadata)] %>% {gsub('ID','',.)} %>% {paste(GENOTYPE, ., sep='_')}
        TRIAL = metadata[grep('TRIAL', metadata)] %>% {gsub('TRIAL','',.)}
        mydata$GENOTYPE = GENOTYPE
        mydata$ID = paste(DATE, ID, sep='_')
        mydata$ID_TRIAL = paste(DATE, ID, TRIAL, sep='_')
        mydata$cell = with(mydata, paste(ID_TRIAL, cell, sep='_'))

        # add stimulus info
        mydata$stim = 0
        for(i in 1:length(puff_start_frames))
            mydata$stim[with(mydata, time>=puff_start_frames[i]/fps & time<puff_end_frames[i]/fps)] = 1

        # add time.rel
        mydata$time.rel = NA
        for(i in 1:length(ONtime)){
            mydata$time.rel[with(mydata, time>=(ONtime[i]-10) & time<(ONtime[i]+20))] =
                mydata$time[with(mydata, time>=(ONtime[i]-10) & time<(ONtime[i]+20))] - ONtime[i]
        }

        # export
        fwrite(mydata, paste0(mydir, '/mydata.csv'), row.names=F)
        print('done')

        ### bin time
        print('binning mydata...')
        mydata.bin =
            mydata %>%
            mutate(time = round(time  %/% targetdt * targetdt, 1), time.rel = round(time.rel  %/% targetdt * targetdt, 1)) %>%
            group_by(cell,time) %>%
            reframe(time.rel=time.rel[1], GENOTYPE=GENOTYPE[1], ID=ID[1], ID_TRIAL=ID_TRIAL[1], LR=LR[1], stim=max(stim, na.rm=T), intensity=mean(intensity))
        mydata.bin = mydata.bin[order(mydata.bin$time),]

        # add intensity relative to preceding 5s
        mydata.bin$phase = NA
        mydata.bin$intensity_rel = NA
        for(h in 1:length(ONtime)){
            mydata.bin$phase[with(mydata.bin, time >= (ONtime[h]-10) & time < (ONtime[h]+20))] = myschedule[h]
            mydata.bin$intensity_rel[with(mydata.bin, time >= (ONtime[h]-10) & time < (ONtime[h]+20))] = 
                with(mydata.bin,
                     intensity[time >= (ONtime[h]-10) & time < (ONtime[h]+20)] - mean(intensity[time >= (ONtime[h]-10) & time < ONtime[h]])
                )
        }

        # export
        fwrite(mydata.bin, paste0(mydir, '/mydata.bin.csv'), row.names=F)
        print('done')

        ### update counter
        counter = counter + 1
    }
}
