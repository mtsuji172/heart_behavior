#!/usr/bin/python3

import numpy as np
import argparse
import cv2
import time
import imutils
import math
import pandas as pd
from pathlib import Path
import json
import glob
import multiprocessing
import os

############################
# params
############################

# args
ap = argparse.ArgumentParser()
ap.add_argument('-d','--dir', type=str, help='path to a heart dir')
ap.add_argument('--display', type=str, default='n', help='display frames? y/n')
ap.add_argument('--overwrite', type=str, default='n', help='overwrite? y/n')
args = vars(ap.parse_args())

# paths
root_path = '/'.join(args['dir'].split('/')[:-2])+'/'
video_path = args['dir']+'avi/'
out_path = args['dir']+'track/'
Path(out_path).mkdir(parents=True, exist_ok=True)

# algorithms
params = []
method = cv2.calcOpticalFlowFarneback
params = [0.5, 3, 15, 3, 5, 1.2, 0]

# video
metadata = json.load(open('../../params/general.json'))
fps = metadata['fps']
ncores = metadata['ncores']

# resizing of frame
file_size = (160, 100)
x, y, w, h = (0, 0, file_size[0], file_size[1])

# threshold on magnitude
magthresh = 2


############################
# functions
############################

def get_expansion(mag, ang):

    # determine the center of ROI
    center_y = int(h/2)

    # calc motion of each pixel (x,y), relative to the center... moving closer or away?
    expansion_upper = np.sum(np.sin(ang[:center_y,:]) * mag[:center_y,:])
    expansion_lower = np.sum(np.sin(ang[center_y:,:]) * mag[center_y:,:])

    # return
    return(expansion_lower - expansion_upper)


def dense_optical_flow(video):

    # Read the video and first frame
    print(video)
    cap = cv2.VideoCapture(video)
    ret, old_frame = cap.read()

    # resize the frame
    old_frame = cv2.resize(old_frame, dsize=file_size)

    # set up path for output video
    fourcc = cv2.VideoWriter_fourcc(*'XVID')
    outvid = cv2.VideoWriter(video.replace('.avi','_label.avi'),fourcc,fps,(w,h))

    # create HSV & make Value a constant
    hsv = np.zeros_like(old_frame)
    hsv[..., 1] = 255

    # convert to grayscale
    old_frame = cv2.cvtColor(old_frame, cv2.COLOR_BGR2GRAY)

    # normalize
    old_frame = cv2.normalize(old_frame, None, 0, 255, cv2.NORM_MINMAX)

    # loop over frames
    movement = []
    expansion = []
    counter = 0
    while True:

        # Read the next frame
        ret, new_frame = cap.read()
        if not ret:
            break

        # resize the frame
        new_frame = cv2.resize(new_frame, dsize=file_size)

        # copy
        frame_copy = new_frame.copy()

        # convert to grayscale
        new_frame = cv2.cvtColor(new_frame, cv2.COLOR_BGR2GRAY)

        # normalize
        new_frame = cv2.normalize(new_frame, None, 0, 255, cv2.NORM_MINMAX)

        # Calculate Optical Flow
        flow = method(old_frame, new_frame, None, *params)

        # Encoding: convert the algorithm's output into Polar coordinates
        mag, ang = cv2.cartToPolar(flow[..., 0], flow[..., 1])

        # threshold of mag
        mag[mag < magthresh] = 0

        # Use Hue and Value to encode the Optical Flow
        hsv[..., 0] = ang * 180 / np.pi / 2
        hsv[..., 2] = cv2.normalize(mag, None, 0, 255, cv2.NORM_MINMAX)

        # Convert HSV image into BGR for demo
        bgr = cv2.cvtColor(hsv, cv2.COLOR_HSV2BGR)

        # Update the previous frame
        old_frame = new_frame

        # calculate expansion index
        expansion_current = get_expansion(mag, ang)
        expansion.append(expansion_current)

        # determine color of the text on frame
        if expansion_current == 0:
            textCol = (255,255,255)
        elif expansion_current > 0:
            textCol = (255,0,0)
        else:
            textCol = (0,0,255)

        # put expansion index on frame
        cv2.putText(frame_copy, str(round(expansion_current, 0)), (10,10), cv2.FONT_HERSHEY_SIMPLEX, 0.3, textCol, 1)

        # show frame
        if args['display']=='y':
            cv2.imshow("video", np.vstack((frame_copy, bgr)))
            time.sleep(.1)
            if cv2.waitKey(1) & 0xFF == ord('q'):
                break

        # write to video
        outvid.write(bgr.astype('uint8'))

        # update counter and proceed
        counter += 1

    # clean up
    if args['display']=='y':
        cv2.destroyAllWindows()
    outvid.release()

    # save
    out = pd.DataFrame(expansion, columns=['expansion'])
    if out is not None:
        outname = video.split('/')[-1].replace('.avi','.csv')
        out.to_csv(out_path+outname)

    return

#############################3
# main
#############################3

# if params file not found, generate 
if not os.path.exists(root_path+'params.R'):
    print("Cannot find 'params.R'! Let's create one...")
    genotype_set = input('genotype.set:(e.g. c("X", "Y"))\n')
    genotype_set_array = genotype_set.replace('c(','').replace(')','').split(',')
    genotype_colors = "c("
    for g in range(len(genotype_set_array)):
        genotype_colors += ","+genotype_set_array[g]+"='"+input('color for '+genotype_set_array[g]+':\n')+"'"
    genotype_colors = genotype_colors.replace("c(,","c(")+")"
    modify = input("assumming puff_onset_frame = c(6300,12600,18900,25200,31500,37800,44100,50400,56700,63000). Modify? y/n")
    if modify=='y':
        puff_onset_frame = input("type in puff_onset_frame in c(XX, YY) format:\n")
    else:
        puff_onset_frame = "c(6300,12600,18900,25200,31500,37800,44100,50400,56700,63000)"

    with open(root_path+'params.R', 'w') as file:
        file.write('genotype.set = '+genotype_set+'\n')
        file.write('genotype.colors = '+genotype_colors+'\n')
        file.write('puff_onset_frame = '+puff_onset_frame)

# list up video files
videos = glob.glob(video_path+'*.avi')
videos = [video for video in videos if 'label' not in video]

# remove videos if already processed
if args['overwrite']=='n':
    videos = [video for video in videos if not os.path.exists(video_path + video.split('/')[-1].replace('.avi','_label.avi'))]
print("videos found: ")
print([video.split('/')[-1] for video in videos])

# estimate optical flow
if len(videos) > 1:
    pool = multiprocessing.Pool(processes=ncores)
    pool.map(dense_optical_flow, videos)
elif len(videos)==1:
    dense_optical_flow(videos[0])

# estimate beat
os.system("Rscript detectBeats.R "+args['dir'])
