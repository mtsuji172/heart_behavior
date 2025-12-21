char command;
long fps = 70;
int HcamPin = 3;
int BcamPin = 4;
int puffPin = 12;
int inpin = 10;
long count = 0;
int serinput = 0;
long interval = 90;
long npuff_tot = 10;
long recordLen = interval * npuff_tot + 30;
long puff_start_frames[10] =
  {6300,12600,18900,25200,31500,37800,44100,50400,56700,63000};
long puff_end_frames[10] =
  {6335,12635,18935,25235,31535,37835,44135,50435,56735,63035};
long fend = fps * recordLen;

void setup(){
  pinMode(puffPin, OUTPUT);
  pinMode(HcamPin, OUTPUT);
  pinMode(BcamPin, OUTPUT);
  pinMode(inpin, INPUT);
  Serial.begin(115200);
  Serial.setTimeout(100);
}

void puff(){
  for(int i=0; i<npuff_tot; i++){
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
    byte serinput = Serial.read() - 48;

    if(serinput==9){
      // puffs for testing purposes
      for(int i=0; i<1; i++){
        PORTB = B00010000;
        delay(500);
        PORTB = B00000000;
        delay(9500);
      }
    }
    
    if(serinput==0){

      //initiate the recording & solenoid control
      while(true){
        // update count
        unsigned long currentMillis = millis();
        count += 1;

        // if fend, break
        if(count == fend){
          break;
        }

        // get an image from Hcam and Bcam (direct port manipulation for speed)
        PORTD = B00011000;
        delayMicroseconds(1000);
        PORTD = B00000000;

        // turn ON/OFF solenoid if timing is right
        puff();

        // fps control
        unsigned long loopTime = millis() - currentMillis;
        delayMicroseconds((1000/fps-loopTime)*1000);
      }
    }
   delay(1000);
  }
}
