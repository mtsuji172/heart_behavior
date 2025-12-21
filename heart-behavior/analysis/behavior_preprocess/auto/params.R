
### paths
path2meta = paste0(root, 'metadata/')
path2label = paste0(root_behavior, 'render/manual/csv/')
path2prediction = paste0(root_behavior, '/csv/')
path2standard = paste0(root_behavior, 'csv_standard/')
path2speed = paste0(root_behavior, 'csv_speed/')
path2svmmodel = '../svm_model/'
path2svmout = paste0(root_behavior, 'svm_out/')
path2fictrac = paste0(root_behavior, 'fictrac/')

dir.create(path2label, showWarnings=F, recursive=T)
dir.create(path2prediction, showWarnings=F, recursive=T)
dir.create(path2standard, showWarnings=F, recursive=T)
dir.create(path2speed, showWarnings=F, recursive=T)
dir.create(path2svmmodel, showWarnings=F, recursive=T)
dir.create(path2svmout, showWarnings=F, recursive=T)
dir.create(path2fictrac, showWarnings=F, recursive=T)


video.dim = c(640, 480)
colpalette = c('eye'='red',
               'head-thorax-joint'='orange',
               'thorax-abs-joint'='orange',
               'abs_tip'='black',
               'leg_f_1'='blue',
               'leg_f_2'='blue',
               'leg_f_3'='blue',
               'leg_m_1'='green',
               'leg_m_2'='green',
               'leg_m_3'='green',
               'leg_h_1'='magenta',
               'leg_h_2'='magenta',
               'leg_h_3'='magenta')

skelton =
    list(
        c('eye','head-thorax-joint'),
        c('head-thorax-joint','thorax-abs-joint'),
        c('thorax-abs-joint','abs_tip'),
        c('thorax-abs-joint','leg_f_1'),
        c('leg_f_1','leg_f_2'),
        c('leg_f_2','leg_f_3'),
        c('thorax-abs-joint','leg_m_1'),
        c('leg_m_1','leg_m_2'),
        c('leg_m_2','leg_m_3'),
        c('thorax-abs-joint','leg_h_1'),
        c('leg_h_1','leg_h_2'),
        c('leg_h_2','leg_h_3')
    )
n.bone = length(skelton)

mylag = as.integer(fps/10) # calculate speed of each body part per 0.1s bin


label.set = c(
	      'walk',
	      'stop',
          'stuck',
	      'groom-head',
	      'groom-forelegs',
	      'groom-thorax',
	      'groom-abs',
	      'groom-others'
            )
response.set = c(label.set, 'NC')
ethogram_colors = 
	c(
      'walk'='red3',
      'stop'='gray40',
      'stuck'='white',
      'groom-head'='deepskyblue3',
      'groom-forelegs'='deepskyblue3',
      'groom-thorax'='deepskyblue3',
      'groom-abs'='deepskyblue3',
      'groom-others'='deepskyblue3'
    )
