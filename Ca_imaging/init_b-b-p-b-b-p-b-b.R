sessionDuration = 80 #[s]
fps = 150
ONtime = c(20,50)
OFFtime = ONtime+10 # ONtime defined in init_XXX.R
puffwindow = data.frame(y1=c(-Inf), y2=c(Inf), x1=c(ONtime), x2=c(OFFtime), mycol=c('puff'))
myschedule = c(1,1)
puff_start_frames = c(3000+150*(0:9), 7500+150*(0:9))
puff_end_frames = puff_start_frames + 75
