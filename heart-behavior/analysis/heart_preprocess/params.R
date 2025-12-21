peakthresh = 0
shrink2expand_lag = 7 # frames
P2Pinterval_thresh = 4 # frames
meta.set = c('DATE','GENOTYPE','ID','DPE')
path2beat = paste0(root, 'heart/beats/')
path2beatmode = paste0(root, 'heart/CNN_beatmode_out/')
direction.set = c('F','R')
HR_colors = c('fast'='red', 'slow'='deepskyblue3')
CO_colors=c('CO.F'='red3','CO.R'='lightblue3','CO.tot'='gray70')
variable.set = c('HR','FRratio','HR.F','HR.R','HR.F.net','HR.R.net','CO.F','CO.R','HRV')
