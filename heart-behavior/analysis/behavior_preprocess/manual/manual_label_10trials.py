#!/usr/bin/python

import cv2
import time
import imutils
import csv
import glob
import os
import argparse
import pandas as pd

#############################
# params
#############################

# argparse
ap = argparse.ArgumentParser()
ap.add_argument('-d', '--dir', type=str, help='path to dir containing videos')
ap.add_argument('-k', '--keyword', type=str, default='*', help='pick files containing this keyword')
ap.add_argument('-m', '--mode', type=str, default='no-overwrite', help='"no-overwrite": if file exist, skip, "update": update the existing files, "overwrite": if file exists, overwrite')
args = vars(ap.parse_args())

# output location
outdir_root = args['dir'] + 'manual/'
outdir_avi = outdir_root + 'avi/'
outdir_csv = outdir_root + 'csv/'
os.system("mkdir " + outdir_root)
os.system("mkdir " + outdir_avi)
os.system("mkdir " + outdir_csv)

# video
fps = 70
interval = 90
ntrials = 10
recording_duration = ntrials * interval + 30
extension = '.AVI'
fourcc = cv2.VideoWriter_fourcc('M','J','P','G')
label_by = int(fps / 4) # every 0.25s
frames_to_label = []
for i in range(1, (ntrials+1)):
    frames_to_label.extend(range((interval * i - 10) * fps, (interval * i + 10) * fps))
frames_to_label = [x for x in frames_to_label if x % label_by == 0]

#############################
# functions
#############################

def read_video(myvideo):

    # get video
    camera = cv2.VideoCapture(myvideo)

    # loop over images
    counter = 0
    imgs = []
    while True:
        # grab the current frame
        (grabbed, frame) = camera.read()

        if (not grabbed) or (counter > recording_duration * fps):
            break

        if counter in frames_to_label:
            imgs.append(frame)
        counter += 1

    return(imgs)

def label(myvideo):

    # define outname
    outname_csv = outdir_csv + myvideo.split('/')[-1].replace(extension,'.csv')
    outname_avi = outdir_avi + myvideo.split('/')[-1]

    # get video
    print('reading video...')
    imgs = read_video(myvideo)
    stop_frame = len(imgs) - 1
    print(len(imgs))

    # define frame size
    height, width, channels = imgs[0].shape
    img_size = (width, height)

    # prep backup imgs
    imgs_ori = imgs.copy()

    # if mode='update', extract labels from the existing file
    if (args['mode']=='update') & (os.path.exists(outname_csv)):
        existingfile = pd.read_csv(outname_csv)
        labels = existingfile['label'].tolist()
        mistrack = existingfile['mistrack'].tolist()
        frame = existingfile['frame'].tolist()
        print("registered labels/ mistrack successfully read!")
    else:
        labels = ['NA' for x in range(fps*recording_duration)]
        mistrack = [0 for x in range(fps*recording_duration)]
        frame = [x for x in range(fps*recording_duration)]

    # loop over images
    counter = 0
    skip = False
    while True:

        # grab the current img
        img = imgs[counter].copy()
        cv2.putText(img, 'img: '+str(counter)+'/'+str(''), (30,30), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)
        cv2.putText(img, 'label: '+str(labels[frames_to_label[counter]]), (30,60), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)
        cv2.putText(img, 'mistrack: '+str(mistrack[frames_to_label[counter]]), (30,90), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)

        # show imgs
        cv2.imshow("img", img)

        # choose action
        key = cv2.waitKey(1) & 0xFF

        # if Esc, skip without saving anything
        if key==ord("\x1b"):
            skip = True
            break

        # if arrow-right, continue to next frame
        elif key==ord("n"):
            if counter >= stop_frame:
                print("already the last frame!")
            else:
                counter += 1
            continue

        # if arrow-left, back to previous frame
        elif key==ord("p"):
            if counter <= 0:
                print("already the initial frame!")
            else:
                counter -= 1
            continue

        # if the `q` key is pressed, break from the lop
        elif key == ord("q"):
            break

        # else
        else:
            # register pose name
            if key==ord("s"):
                labels[frames_to_label[counter]] = 'stop'

            elif key==ord("w"):
                labels[frames_to_label[counter]] = 'walk'

            elif key==ord("1"):
                labels[frames_to_label[counter]] = 'groom-forelegs'

            elif key==ord("2"):
                labels[frames_to_label[counter]] = 'groom-head'

            elif key==ord("3"):
                labels[frames_to_label[counter]] = 'groom-thorax'

            elif key==ord("4"):
                labels[frames_to_label[counter]] = 'groom-abs'

            elif key==ord("5"):
                labels[frames_to_label[counter]] = 'groom-others'

            elif key==ord("t"):
                labels[frames_to_label[counter]] = 'stuck'

            # register mistrack (0 or 1)
            elif key==ord("b"):
                if mistrack[frames_to_label[counter]]==0:
                    mistrack[frames_to_label[counter]] = 1
                else:
                    mistrack[frames_to_label[counter]] = 0

        # update frame
        img = imgs_ori[counter].copy()
        cv2.putText(img, 'img: '+str(counter)+'/'+str(stop_frame), (30,30), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)
        cv2.putText(img, 'label: '+str(labels[frames_to_label[counter]]), (30,60), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)
        cv2.putText(img, 'mistrack: '+str(mistrack[frames_to_label[counter]]), (30,90), cv2.FONT_HERSHEY_SIMPLEX, 1, (255,255,255), 2)
        imgs[counter] = img.copy()
        cv2.imshow("img", img)

    # save files if not skip
    if not skip:
        # output a file
        df = pd.DataFrame({'frame': frame, 'label': labels, 'mistrack': mistrack})
        df.to_csv(outname_csv)

        # output video
        out = cv2.VideoWriter(outname_avi, fourcc, fps, img_size)#, 0)
        for x in range(len(imgs)):
            out.write(imgs[x].astype('uint8'))
        out.release()

    # cleanup the camera and close any open windows
    cv2.destroyAllWindows()


#############################
# main
#############################
# list files
myfiles = glob.glob(args["dir"]+'*'+extension)

# if pick files with specified keyword
if args['keyword'] != '*':
    myfiles = [x for x in myfiles if args['keyword'] in x]

# if labeling file already exists, skip
if args['mode']=='no-overwrite':
    label_files_full = glob.glob(outdir_csv+'*.csv')
    label_files = [x.split('/')[-1] for x in label_files_full]
    myfiles = [x for x in myfiles if x.split('/')[-1].replace(extension,'.csv') not in label_files]

print([x.split('/')[-1] for x in myfiles])

# labeling
for myfile in myfiles:
    print(myfile)
    label(myfile)
