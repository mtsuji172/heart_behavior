char command;
int fps = 70;
int HcamPin = 3;
int BcamPin = 4;
int puffPin = 12;
int count = 0;
int serinput = 0;
int interval = 90;
int ntrials = 10;
int recordLen = interval * ntrials + 30;
// baseline: beat_len=7, rest_len=7. pulse_len = 5 was too long. pulse_len=2 looked good. pulse_len=1 even better.
int puff_start_frames[10] = {6315,12615,18915,25215,31515,37815,44115,50415,56715,63015};
int puff_end_frames[10] = {6317,12617,18917,25217,31517,37817,44117,50417,56717,63017};
int fend = fps * recordLen;

void setup(){
  pinMode(puffPin, OUTPUT);
  pinMode(HcamPin, OUTPUT);
  pinMode(BcamPin, OUTPUT);
  Serial.begin(115200);
  Serial.setTimeout(100);
}

void puff(){
  for(int i=0; i<10; i++){
    if(count==puff_start_frames[i]){
      PORTB = B00010000;
    }
    if(count==puff_end_frames[i]){
      PORTB = B00000000;
    }
  }
}

void loop(){
  if(Serial.available()>0){
    //initiate the recording & solenoid control
    while(true){
      // update count
      unsigned long currentMillis = millis();
      count += 1;

      // if fend, break
      if(count==fend){
        break;
      }

      // get an image from Hcam and Bcam
      PORTD = B00011000;
      delayMicroseconds(1000);
      PORTD = B00000000;

      // turn ON/OFF solenoid if timing is right
      puff();

      // fps control
      unsigned long loopTime = millis() - currentMillis;
      delayMicroseconds((1000/fps-loopTime)*1000);
    }
   delay(1000);
  }
}
