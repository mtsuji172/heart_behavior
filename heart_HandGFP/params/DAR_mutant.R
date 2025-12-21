### common
trialduration = 130 # s
meta.set = c('DATE','GENOTYPE','DPE','ID','TRIAL')
jet.colors <- colorRampPalette(c("#00007F", "blue", "#007FFF", "cyan", "#7FFF7F", "yellow", "#FF7F00", "red", "#7F0000"))
base.window = c(10, 60)
puff.window = c(60, 70)
puff.windows = list(c(61,71),c(61,66),c(66,71),c(71,76))
puffwindow = data.frame(y1=c(-Inf), y2=c(Inf), x1=puff.window[1], x2=puff.window[2], mycol=c('puff'))
mycolors_windowave = c('base'='black','puff'='red')

### sample-specific
mydir = 'Rao_series/monoamine_receptor_mutant/DAR_mutant/'
plotdir = paste0(root, mydir, 'plots/')
dir.create(plotdir, showWarnings=F, recursive=T)
genotype.set = c('HandGFP','HandGFP-Dop1R1attP','HandGFP-Dop1R2attP','HandGFP-Dop2RattP','HandGFP-DopEcRattP')
mycolors = c('HandGFP'='black','HandGFP-Dop1R1attP'='gray40','HandGFP-Dop1R2attP'='blue','HandGFP-Dop2RattP'='blue','HandGFP-DopEcRattP'='gray40')
