rotateBy = function(x,y){
    if(y >= 0 & x >= 0) rotate.by = atan(y/x)
    if(y < 0 & x >= 0) rotate.by = atan(y/x)
    if(y >= 0 & x < 0) rotate.by = atan(y/x)
    if(y < 0 & x < 0) rotate.by = atan(y/x)
    return(rotate.by)
}

# subtraction
subtract = function(vec, num){
    return(vec - num)
}

# custom dcast
dcast = function(mydata){
    # generate columns of e.g. eye.x, eye.y,...
    node.set = unique(mydata$node)
    out = 
        lapply(1:length(node.set), function(n){
           mydata.n = subset(mydata, node==node.set[n], select=-c(t,node))
           colnames(mydata.n) = paste0(node.set[n],c('.x','.y'))
           mydata.n
        }) %>% bind_cols
    out$t = mydata$t %>% unique
    return(out)
}

# transform each fly into the "standard" fly
standardize = function(mydata){

    ### get "average" position for each node
    node.set = unique(mydata$node)
    mydata.average = 
        lapply(1:length(node.set), function(n){
           mydata.n = subset(mydata, node==node.set[n])
           out = mydata.n[1,] %>% select(-'t')
           out$x = mean(mydata.n$x, na.rm=T)
           out$y = mean(mydata.n$y, na.rm=T)
           out
        }) %>% bind_rows

    ### centerize (so average thorax-abs-joint coord comes to (0,0))
    mydata$x = mydata$x - subset(mydata.average, node=='thorax-abs-joint')$x
    mydata$y = mydata$y - subset(mydata.average, node=='thorax-abs-joint')$y

    ### rotate so the body axis gets horizontal
    # calculate the angle of body axis to get rotation matrix
    bodyaxis = 
        subset(mydata.average, node=='head-thorax-joint', select=c(x,y)) -
        subset(mydata.average, node=='thorax-abs-joint', select=c(x,y))
    abs_tip = subset(mydata.average, node=='abs_tip')
    head_thorax_joint = subset(mydata.average, node=='head-thorax-joint')
    bodysize = sqrt((head_thorax_joint$x - abs_tip$x)^2 + (head_thorax_joint$y - abs_tip$y))
    rotate.by = with(bodyaxis, rotateBy(x,y))
    rotm <- matrix(c(cos(rotate.by),-sin(rotate.by),sin(rotate.by),cos(rotate.by)),ncol=2)

    # rotate everything
    mydata.mat = subset(mydata, select=-c(t,node)) %>% as.matrix
    mydata.horizontal =
        rotm %*% t(mydata.mat) %>% t %>% as.data.frame
    colnames(mydata.horizontal) = c('x','y')
    mydata.horizontal$node = mydata$node
    mydata.horizontal$t = mydata$t

    ### standardize the size (so bodysize is equal to 1)
    mydata.norm = mydata.horizontal
    mydata.norm$x = mydata.norm$x / bodysize
    mydata.norm$y = mydata.norm$y / bodysize

    ### return
    return(mydata.norm)
}


apply_svm = function(myfile){
        # read SLEAP track (coordiates and speed of each node)
        mydata.standard = read.csv(paste0(path2standard, myfile))
        mydata.standard.dcast = dcast(mydata.standard)
        mydata.speed = read.csv(paste0(path2speed, myfile))
        mydata.speed.dcast = reshape2::dcast(mydata.speed, t ~ node)

        # merge
        mydata.merge = merge(mydata.standard.dcast, mydata.speed.dcast, by='t')

        # omit NA
        mydata.merge = na.omit(mydata.merge)

        # predict
        pose_pred = predict(svmfit, select(mydata.merge, -'t'))
        out = data.frame(frame = mydata.merge$t, label = pose_pred)

        # get metadata
        metadata_nopath = myfile %>% {gsub('.csv','.json',.)}
        metadata = rjson::fromJSON(file=paste0(path2meta, metadata_nopath)) %>% as.data.frame
        out = data.frame(out, metadata)

        # assign trial numbers
        trial = rep(NA, nrow(out))
        for(i in 1:length(puff_onset_frame)){
            trial[out$frame>=(puff_onset_frame[i]-45*fps) & out$frame<(puff_onset_frame[i]+45*fps)] = i
        }
        out$trial = trial
        
        # assign unique IDs
        out$uniq = with(out, paste(DATE, GENOTYPE, ID, sep='_'))
        out$uniq_trial = with(out, paste(uniq, trial, sep='_'))
 
        # assign frames relative to puff onset
        trial.set = unique(out$trial) %>% na.omit %>% as.integer
        trial = out$trial
        trial[is.na(trial)] = -1 #NA produces error in later steps
        frame.rel = rep(NA, nrow(out)) 
        for(h in 1:length(trial.set)){
            frame.rel[trial==trial.set[h]] = out$frame[trial==trial.set[h]] - puff_onset_frame[h]
        }
#        frame.rel[which(frame.rel > 70 * fps)] = NA # for manual labeling data
        out$frame.rel = frame.rel
        out$time.rel = out$frame.rel / fps

        # remove rows with no label
        out = subset(out, label!='')

        ### for manual labeling only... not applicable to SLEAP labels ###
#        # oversample for consistency with beat data (beat data cannot be downsampled as it can end up masking beats)
#        trial.set = unique(out$trial)
#        out.oversample = 
#            lapply(1:length(trial.set), function(h){
#                out.h = subset(out, trial==trial.set[h])
#                lapply(1:(nrow(out.h)-1), function(r){
#                     gap = out.h$frame[c(r, r+1)] %>% diff
#                     out =
#                         lapply(1:gap, function(x){
#                             out.h[r,]
#                         }) %>% bind_rows # out[r:(r+gap-1),] won't work for r = (nrow(out.h)-1)
#                     out$frame = seq(out.h$frame[r], out.h$frame[r+1]-1)
#                     out$frame.rel = seq(out.h$frame.rel[r], out.h$frame.rel[r+1]-1)
#                     out
#                 }) %>% bind_rows
#             }) %>% bind_rows
#        out.oversample$time.rel = out.oversample$frame.rel / fps
#        out = out.oversample
#        ######################################################################################

        # out
        write.csv(out, paste0(path2svmout, myfile), row.names=F)
}
