### common
trialduration = 130 # s
meta.set = c('DATE','GENOTYPE','DPE','ID','TRIAL')
jet.colors <- colorRampPalette(c("#00007F", "blue", "#007FFF", "cyan", "#7FFF7F", "yellow", "#FF7F00", "red", "#7F0000"))
ncores = 5
base.window = c(10, 60)
puff.window = c(60, 70)
puffwindow = data.frame(y1=c(-Inf), y2=c(Inf), x1=c(puff.window[1]), x2=c(puff.window[2]), mycol=c('puff'))
mycolors_windowave = c('base'='black','puff'='red')

### sample-specific
root = '/media/masato/Heart1/file/heart_track_conicalchamber_SP8/data/'
mydir = paste0(root, 'CS/')
plotdir = paste0(mydir, 'plots/')
dir.create(plotdir, showWarnings=F)
genotype.set = 'HandGFP'
mycolors = c('HandGFP'='black')
