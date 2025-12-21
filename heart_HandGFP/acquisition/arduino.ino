char command;
uint8_t puffpin = 11;

void setup(){
    pinMode(puffpin, OUTPUT);
    digitalWrite(puffpin, LOW);
    Serial.begin(115200);
}

void loop(){
    if(Serial.available()>0){
        command = Serial.read();
        if(command=='0'){
            digitalWrite(puffpin, HIGH);
        }
        if(command=='1'){
            digitalWrite(puffpin, LOW);
        }
    }
}
