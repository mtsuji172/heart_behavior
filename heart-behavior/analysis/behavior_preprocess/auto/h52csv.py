#!/usr/bin/python
# usage: python h52csv.py full/path/to/parentdir/of/.h5

import h5py
import pandas as pd
import numpy as np
import os
import glob
import csv
import sys
import multiprocessing as mp
from pathlib import Path

###parameters
path2h5 = sys.argv[1]
path2csv = '/'.join(path2h5.split('/')[:-2])+'/csv/'
Path(path2csv).mkdir(parents=True, exist_ok=True)

if not os.path.exists(path2h5):
    print('h5 file not found! exiting...')
    sys.exit()
csv_colmuns = ['t','node','x','y']

### functions
def worker(myfile):
    #read h5
    with h5py.File(myfile,'r') as f:
        # if csv already exists, skip
        csvname = path2csv + myfile.split('/')[-1].replace('.h5','.csv')
        if os.path.exists(csvname):
            return

        #make nodelist
        nodelist = []
        for i in range(len(f['node_names'][:])):
            node = f['node_names'][i].decode()
            nodelist.append(node)

        #make csv data
        csv_data = []
        tracks_0 = f['tracks'][0]
        frame_num = len(tracks_0[0][0][:])

        # loop over nodes
        for node_num,node in enumerate(nodelist):
            node_data = []
            for frame in range(frame_num):
                t = int(frame+1)
                x = float(tracks_0[0][node_num][frame])
                y = float(tracks_0[1][node_num][frame])
                node_data.append([t,node,x,y])

            #make pandas dataframe from xy data
            node_array = np.array(node_data)
            df_nodexy = pd.DataFrame(node_array[:,[2,3]])

            #convert missing values
            df_nodexy_converted = df_nodexy.astype(float).interpolate()
            node_array[:,[2,3]]= df_nodexy_converted.values.tolist()

            #add node data
            csv_data = csv_data + node_array.tolist()

        #make csv file
        with open(csvname,'a') as f:
            writer = csv.writer(f)
            writer.writerow(csv_colmuns)
            writer.writerows(csv_data)

### main

# list up h5 files
myfiles = glob.glob(path2h5+"*.h5")
print(myfiles)

# prep multiprocessing
pool = mp.Pool(mp.cpu_count()-1)
pool.map(worker, myfiles)
