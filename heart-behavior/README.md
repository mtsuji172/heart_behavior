Data acquisition (files are stored in the "acquisition" folder):
an appropriate arduino file was first uploaded to an arduino. Heart and behavior data were then acquired with record.py program. The configuration for the heart recording camera is given in CS135MUN.json file.

Data analysis (files are stored in the "analysis" folder):
The heart and behavior data were first pre-processed separately.

[Heart pre-processing]
The frame-to-frame motion of the heart was first calculated iwth track.py program. The resultant csv was further passed to detectBeats.R program to detect frames where the heart was shrunk most (systole peak). M-mode images were generated using generate_Mmode.py program. The performance of such automatic analysis was compared to manual labeling results using main.R file contained in the "auto-vs-manual" folder.


[Behavior pre-processing]
The track.sh program executed the following:
first, the body parts of the fly in each frame were automatically tracked using SLEAP algorithm. The resultant csv file was passed to standardize-speed-SVM.R program for standardizing each fly into a standard body size, calculate speed of each body parts between frames, and SVM-based pose prediction. Standardization performance was manually inspected with diagnose_standardization.R program. Our custom SVM-based pose prediction program was trained with train_SVM.R program, which incorporated the coordinates and speed of each body part as predictors and manually-labeled poses as dependent variable.

[Heart-behavior integrated analysis]
Pre-processed heart and behavior data were then merged frame-wise for integrated analysis in main.R
