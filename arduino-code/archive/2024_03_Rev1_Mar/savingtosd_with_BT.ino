#include <SPI.h>
#include <SD.h>
//#include <Wire.h>
#include "Mux.h"
#include "Virtuino_Code.h"

//To DISABLE BT, comment out next line; instead, the arduino is connected to a PC and output goes to Arduino Monitor
#define USE_BLUETOOTH

//pin 4 screws up the current SD card
#define MUX_ENABLE 3

//Adafruit_ADS1115 ads1115;

float gain;
uint32_t m;
File logfile;
char filename[]="Data_1##.csv";
int16_t adc0;
float temp_voltage;
int16_t adc1;
float mag_voltage;

// cannot use pin 4!  (cheap) SD card reader is using both PIN 4 and PIIN 10 !!!
//#define MUX_ENABLE 3

using namespace admux;
/*
 * Creates a Mux instance.
 *
 * 1st argument is the SIG (signal) pin (Arduino analog input pin A0).
 * 2nd argument is the S0-S3 (channel control) pins (Arduino pins 5,6,7).
 */
Mux mux1(Pin(A0, INPUT, PinType::Analog), Pinset(7,6,5));

void setup()
{
#ifdef USE_BLUETOOTH
  // initialize BT serial:
  Serial1.begin(9600);
  inputBuffer.reserve(200); // reserve 200 bytes for the inputBuffer:
#endif
  // Mux needs to be fully seated in bread board!
  pinMode(MUX_ENABLE, OUTPUT);    // sets the digital pin MUX_ENABLE as output
  digitalWrite(MUX_ENABLE, LOW);  //enable MUX, it is active LOW

   Serial.begin(1000000); 
   delay(2000); //  Wait for serial port to connect
  Serial.println("check 1");
  //Serial.println("Starting ads1115");
  //if(ads1115.begin()){
  //  Serial.println("ADC did start.");
  //}

 // Serial.println("Setting gain.");
 // ads1115.setGain(GAIN_TWOTHIRDS);
  pinMode(10,OUTPUT);
  Serial.println("Initializing SD card...");
  m=0;
  while (!SD.begin(10)){
    if (m>5)
    {
      Serial.println("Card failed, or not present.");
      return;
    }
    else
    {
      m++;
      delay(1000);
    }
  }

  //find a filename not yet used
  for (uint8_t i=0; i < 100; i++){
    Serial.println(i);
    filename[6] = i/10 + '0';
    filename[7] = i%10 + '0';
    if (!SD.exists(filename)){
      logfile = SD.open(filename, FILE_WRITE);
      logfile.close();
      break;
    }
  }
  Serial.print("Logging to: ");
  Serial.println(filename);
  Serial.println("Finished setup.\n");

  m=0;
}

void loop(){
  //  adc0 = analogRead(A0); //all reads fooor MUX1 are from A0
  //voltage= adc0 * (5.0 / 1023.0);
  //adc1 = analogRead(A1);
  // voltage1= adc1 * (5.0 / 1023.0);

  #ifdef USE_BLUETOOTH
    virtuinoRun();    // serial handler
  #endif

  if ((m&1) == 1)
    digitalWrite(MUX_ENABLE, LOW);  //enable MUX, it is active LOW
  else
    digitalWrite(MUX_ENABLE, HIGH); //disable MUX, just to show what happens to the data lines
  
  //collect data
  //temp_voltage = 5.0 * mux1.read(0) /1023.0; // Reads from channel 0 (returns a value from 0 to 1023) 
  //mag_voltage = 5.0 * mux1.read(1) /1023.0; // Reads from channel 1 (returns a value from 0 to 1023) 

    logfile = SD.open(filename,FILE_WRITE);
    if (SD.exists(filename)){
      logfile.print(m);
      Serial.print(m);
      for (int i=0;i<8;i++)
      {
        // ARE TWO reads still necessary?
        float temp = 5.0 * mux1.read(i) /1023.0; // Reads from channel 0 (returns a value from 0 to 1023) 
         float temp1 = 5.0 * mux1.read(i) /1023.0; // Reads from channel 0 (returns a value from 0 to 1023) 
        logfile.print("\t");
        logfile.print(temp1);
        Serial.print("\t");
        Serial.print(temp1);
        #ifdef USE_BLUETOOTH
          vMemoryWrite(i,temp1);     // replace with sensor variable. Write the sensor value to V memory 5
          //dvMemoryWrite(3,random(100));    // replace with sensor variable. Write the sensor value to DV memory 3
        #endif
      }
      //logfile.print("\t");
      //logfile.print(mag_voltage);
      logfile.println("");
      logfile.close();
      Serial.println("");
      m++; //add one to the count of data points
      //delay(100); // want one reading per X
    }
  }
