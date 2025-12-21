#############################
# workflow
#############################

# train SLEAP model
train-script.sh @sleap code directory

# get body part coordinates of each frame
track.sh

# diagnose standardization
diagnose_standardization.R

### (training) ###
# manually label pose name
manual_label.py

# data4SVMtraining.csv
PCA-hclust.R 

# train SVM
train_SVM.R
##################
