#!/usr/bin/bash

root=$1
model_path="../sleap/models/230712_100220.single_instance.n=6519/"

# prep dirs
mkdir $root"/avi/"
mkdir $root"/h5/"
mkdir $root"/render/"
mkdir $root"/csv/"

# loop over avi files in root
for file in $root/avi/*.AVI
do
    # trim path and extension from file
    file_noext=${file%.AVI}
    file_nopath=${file_noext##*/}

    # AVI -> slp (prediction)
    if [ ! -f "$root"slp/"$file_nopath".slp ]
    then
        sleap-track -m "$model_path" -o "$root"slp/"$file_nopath" --verbosity rich --batch_size 5  "$root"avi/"$file_nopath".AVI #--frame 1-25000 
    fi

    # slp -> h5
    if [ ! -f "$root"/h5/"$file_nopath".h5 ]
    then
    sleap-convert --format analysis -o "$root"/h5/"$file_nopath".h5 "$root"slp/"$file_nopath".slp
    fi

    # video rendering
    if [ ! -f "$root"render/"$file_nopath".AVI ]
    then
    sleap-render -o "$root"render/"$file_nopath".AVI -f 70 "$root"slp/"$file_nopath".slp
    fi
done

# h5 -> csv
python h52csv.py "$root"h5/

# standardize the fly, calculate speed of each node, then predict pose using SVM
Rscript standardize-speed-SVM.R "$root"

# track ball's yaw
python balltrack.py -d "$root"
