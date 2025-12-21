Data acquisition (files are stored in the "acquisition" folder):
The arduino.ino file was first uploaded to an arduino. Heart data was then acquired with record.py program. It involved automatic clicking on "record" button of the LAS-X software (which controlled the confocal microscope) as implemented by mouse.py.

Data analysis (files are stored in the "analysis" folder):
The heart images were first converted to a csv file with avi2csv.py program. The frame-to-frame motion of the heart was then calculated in main.R (or main_npuffs.R for 1s- / 20s- puff experiments)program. The performance of such automatic analysis was compared to manual labeling results using main.R file contained in the "auto-vs-manual" folder.
