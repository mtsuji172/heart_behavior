#!/usr/bin/bash
# Usage: bash trim_video.sh filename-without-path

input="$1"

ffmpeg -ss 00:01:00 -to 00:02:00 -i ./data_full/$input -c copy ./data/$input
