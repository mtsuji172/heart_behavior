#!/usr/bin/python

import glob
import argparse
import numpy as np
from pathlib import Path
from PIL import Image
import multiprocessing
import os

#############################
# params
#############################
ap = argparse.ArgumentParser()
ap.add_argument('-d', '--dir', type=str, help='path to dir containing videos')
args = vars(ap.parse_args())
recordingduration = 130

#############################
# functions
#############################

def convert(myfile):
    # read csv
    mycsv = np.genfromtxt(myfile, delimiter=',')

    # determine the frame that corresponds to 10s since start
    fps = len(mycsv) / recordingduration

    # remove the 1st (time) column
    mycsv_trim = np.array([mycsv[x][1:] for x in range(len(mycsv)) if x >= fps*10])

    # convert to image and save
    im = Image.fromarray(mycsv_trim)
    im.convert("L").save(myfile.replace('.csv','.png'))
    return


#############################
# main
#############################
# prep output dir
Path(args['dir']+"/dPixels_vline_png/").mkdir(parents=True, exist_ok=True)

# list files
myfiles = glob.glob(args['dir']+'dPixels_vline/*.csv')

"""
# list files that have been processed already
myfiles_img = glob.glob(args['dir']+'dPixels_vline_png/*.png')
myfiles_processed = [myfile.split('/')[-1].replace('.png','.csv') for myfile in myfiles_img]

# select files not processed yet
myfiles = [myfile for myfile in myfiles if myfile.split('/')[-1] not in myfiles_processed]
"""

# execute "convert"
#for myfile in myfiles:
#    print(myfile)
#    convert(myfile)
pool = multiprocessing.Pool(processes=6)
pool.map(convert, myfiles)

# transfer files to respective dirs
os.system("mv "+args['dir']+"dPixels_vline/*.png "+args['dir']+"/dPixels_vline_png/")
