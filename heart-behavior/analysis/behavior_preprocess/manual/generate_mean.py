#!/usr/bin/python3

# import the necessary packages
import numpy as np
import argparse
import cv2
from PIL import Image
import os
from progress.bar import IncrementalBar
import pandas as pd
from pathlib import Path
import multiprocessing
from glob import glob

# construct the argument parser and parse the arguments
ap = argparse.ArgumentParser()
ap.add_argument("-d", "--dir", required=True, help="path to a dir containing videos")
args = vars(ap.parse_args())

# video params
frame_size = (640,480)
fourcc = cv2.VideoWriter_fourcc(*'XVID')
fps = 70.0

fmem = 35 # average over fmem frames

def generate_mean(videoPath):

    # define outname
    videoPath_split = videoPath.split('/')
    outname = '/'.join(videoPath_split[:-1])+'/averaged/'+videoPath_split[-1]

    # if outfile already exists, skip
    if os.path.isfile(outname):
        print('already processed. skipping...')
        return

    # prep outfile
    out = cv2.VideoWriter(outname, fourcc, fps, frame_size, False)

    # read video
    camera = cv2.VideoCapture(videoPath)

    # loop over frames
    counter = 0
    mybuffers_p = []
    while True:
        # grab the current frame
        (grabbed, frame_ori) = camera.read()

        # if not grabbed, break
        if not grabbed:
            break

        # frame into grayscale
        frame = cv2.cvtColor(frame_ori, cv2.COLOR_BGR2GRAY)

        # if counter < fmem, continue
        if counter < fmem:
            mybuffer = np.asarray(frame)
            mybuffers_p.append(mybuffer)
            counter += 1
            continue

        # convert to numpy array
        mybuffer = np.asarray(frame)

        # update frames_p
        del mybuffers_p[0]
        mybuffers_p.append(mybuffer)

        # calculate mean
        h = len(frame)
        w = len(frame[0])
        mybuffer_mean = np.zeros((h,w), float)
        for im in mybuffers_p:
            mybuffer_mean += np.array(im, dtype=float)/fmem

        # round values in array
        mybuffer_mean = np.array(np.round(mybuffer_mean), dtype=np.uint8)

        # generate image
        frame_mean = Image.fromarray(mybuffer_mean, mode='L')

        # save mean
        out.write(mybuffer_mean)

        # update counter
        counter += 1

    # cleanup
    camera.release()
    out.release()

# grab all image paths in the input dataset directory
print('loading videos..')
videoPaths = glob(args['dir']+'*.AVI')

# remove files for which 'average' is already generated
videoPaths = [x for x in videoPaths if not os.path.exists(args['dir']+'averaged/' +x.split('/')[-1])]
print(videoPaths)

# prep outdir
os.system('mkdir ' + '/'.join(videoPaths[0].split('/')[:-1]) +'/averaged/')

print('generating mean videos...')
pool = multiprocessing.Pool()
pool.map(generate_mean, videoPaths)
