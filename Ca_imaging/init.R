
##################################
# packages and params common for all analyses
##################################

library(ggplot2)
library(reshape2)
library(stringr)
library(gplots)
library(dplyr)
library(ggrepel)
library(gridExtra)
library(foreach)
library(doParallel)
library(dplR)
library(signal)
library(tidyr)
library(stringr)
library(e1071)

##################################
# general params
##################################
ncore = detectCores()[1] - 2
sessionDuration = 80 #[s]
acceptedrange = .05
pretime = 0
mydt = 80 / 12000
fs = 1/mydt
targetdt = 0.1 #0.5
puff.set = 1:8
myspan = NULL # smoothing factor for fft
cc = c('1'='gray','2'='skyblue','3'='black','4'='red','5'='dodgerblue','6'='gray')
jet.colors = colorRampPalette(c("darkblue", "blue", "deepskyblue3", "mediumseagreen", "orange", "yellow", "lemonchiffon"))
celltype.set = c('ctrl','cut','glued','asahina')
freq.set = 2^(seq(-3,6.2, by=.1)) #seq(0.5, 75, by=0.5)
phase.set = c('base', 'visual.base', 'base.visual', 'puff', 'base.puff', 'puff.previsual', 'visual.puff', 'base.visual.postpuff')
