#!/usr/bin/python3

# This code assumes ThorCam window is open in the upper-left (involves clicking of record bottuns)
# Click on "Rec." bottun of CaptureEx, and the run this program

from ard import Ard
import time
import pymouse

# params
acclimation = 1200
interval = 90
npuff_tot = 10
recordLen = interval * npuff_tot + 30
Hx_select = 45
Hy_select = 11
Hx_rec = 100
Hy_rec = 50

# create airpuff object
arduino = Ard()
mouse = pymouse.PyMouse()

def record():
    # click on "record" on ThorCam to get the camera listen to the following TTL
    print('recording start...')
    mouse.click(Hx_select, Hy_select)
    time.sleep(1)
    mouse.click(Hx_rec, Hy_rec)
    time.sleep(1)

    # wait a bit
    time.sleep(3)

    # send TTL to start recording + puff
    arduino.switch("ON")

    # wait for recordLen
    time.sleep(recordLen+5)

    # click on "record" to terminate
    print('recording done')
    mouse.click(Hx_select, Hy_select)
    time.sleep(1)
    mouse.click(Hx_rec, Hy_rec)
    time.sleep(1)


### main
print("acclimation of "+str(acclimation)+"s...")
time.sleep(acclimation)
print("acclimation...")

# record
record()

# refresh serial connection
arduino.refresh()

print('all recording done')
