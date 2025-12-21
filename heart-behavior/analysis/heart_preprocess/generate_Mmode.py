#/usr/bin/python3

import cv2
import numpy as np
import sys

input_video = sys.argv[1]

def generate_m_mode(video_path, output_path, column_index=None, row_index=None, select_frames=None):
    """
    Generates an M-mode image from a video by stacking pixel columns or rows over time.

    :param video_path: Path to the input video file.
    :param output_path: Path to save the output M-mode image (e.g., 'm_mode.png').
    :param column_index: The vertical column index to use (default: center column).
    :param row_index: The horizontal row index to use (optional, if you want a horizontal M-mode).
    :param select_frames: if you do not wish to generate M-mode for the entire video, specify frames (e.g. range(1000, 2000))
    """
    cap = cv2.VideoCapture(video_path)

    if not cap.isOpened():
        print(f"Error: Could not open video {video_path}")
        return

    m_mode_data = []
    
    # Determine the index if not provided (default to center)
    if column_index is None and row_index is None:
        width = int(cap.get(cv2.CAP_PROP_FRAME_WIDTH))
        column_index = width // 2
        print(f"Using center column: {column_index}")
    
    if column_index is not None:
        mode_type = 'column'
    elif row_index is not None:
        mode_type = 'row'
    if select_frames is not None:
        max_frame = np.max(select_frames)

    counter = 0
    while True:
        # print progress
        print(str(counter), end='\r')

        # read 
        ret, frame = cap.read()
        if not ret:
            break

        if select_frames is not None:
        # if counter exceeded the max frame, break
            if counter > max_frame:
                break

        # if counter is not in select_frames, pass
            if counter in select_frames:

                # Frame is a NumPy array (height, width, channels)
                if mode_type == 'column':
                    # Extract the specified column (all rows, single column, all channels)
                    # The data needs to be reshaped to be a 2D array of (height, 1, 3) for stacking
                    slice_data = frame[:, column_index:column_index+1, :]
                    
                    # normalize the data to [0,255]
                    min_value = np.min(slice_data)
                    max_value = np.max(slice_data)
                    slice_data_norm = (slice_data - min_value) / max_value * 255
                    m_mode_data.append(slice_data_norm)

                elif mode_type == 'row':
                    # Extract the specified row
                    slice_data = frame[row_index:row_index+1, :, :]

                    m_mode_data.append(slice_data_z)

        # update counter
        counter += 1

    cap.release()

    if not m_mode_data:
        print("Error: No frames were processed.")
        return

    # Concatenate the slices along the new axis (time axis)
    # If using columns, the new axis is horizontal. If using rows, it's vertical.
    if mode_type == 'column':
        m_mode_image = np.hstack(m_mode_data)
    elif mode_type == 'row':
        m_mode_image = np.vstack(m_mode_data)
        
    # Save the resulting M-mode image
    cv2.imwrite(output_path, m_mode_image)
    print(f"Successfully generated M-mode image and saved to {output_path}")

# Example usage:
# Replace 'input_video.mp4' with your video file path
# Replace 'm_mode_output.png' with your desired output image path
generate_m_mode(input_video, input_video.replace('.avi','_Mmode.png'), column_index=250, select_frames=range(6300-210, 6300+210))
# To use a specific row instead:
# generate_m_mode('input_video.mp4', 'm_mode_output_row.png', row_index=240, column_index=None)
