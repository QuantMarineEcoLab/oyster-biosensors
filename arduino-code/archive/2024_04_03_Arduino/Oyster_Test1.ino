#include "Arduino.h"
#include <DS3231.h>
#include <Wire.h>
#include <SPI.h>
#include <SD.h>
// Mux.h is a library we installed... Analog-Digital-Multiplexers version 3.0 
// https://github.com/stechio/arduino-ad-mux-lib  (includes the CD74HC4051)
// We can "direct code" our use of the Muxes (skip the library below)... it will be more efficient and may be easier with the array approach
//#include "Mux.h"
#include "uUnixDate.h"

#include "ClockFunctions.h"
// read the comments in the "Virtuino_Code.h" to understand how the BlueTooth data works
#include "Virtuino_Code.h"
#include "BlueTooth_HC06_Config.h"
#include "MyMux.h"

File myFile; // sd-card file
uUnixDate rtc_datetime_unix;
uint32_t rtc_timestamp;

#define CLOCK_DISPLAY_MSEC 10000
#define CLOCK_UPDATE_MSEC 1000
// how often do we need to check for shorts?  Not sure... PwrMgt boards will limit current. Note: this same delay is being used for displaying updates in the monitor
#define PWR_MGT_CHECK_STATUS_MSEC 1000

//Comment these out to suppress the referenced functionality (like displaying something in the serial monitor)
// the following is helpful for testing our code when connected to a PC. COMMENT IT OUT FOR OFF-LINE USE !!!
#define WAIT_FOR_SERIAL_MONITOR
//To DISABLE BT, comment out next line
#define USE_BLUETOOTH
// output info about power management issues/activations/deactivations (every PWR_MGT_CHECK_STATUS_MSEC)
//#define SHOW_PWR_MGT_ALERTS
//show sd card info, comment out to hide sd card info
//#define SHOW_SD_CARD_INFO
//show clock output (every CLOCK_DISPLAY_MSEC)
//#define SHOW_CLOCK_IN_MONITOR
//show clock output (every CLOCK_DISPLAY_MSEC)
//#define DEBUG_CLOCK_RTC_PHONE
// only one of the next two defines should be active (READ_SENSOR_VALUES or USE_RANDOM_SENSOR_VALUES)
#define READ_SENSOR_VALUES
//#define USE_RANDOM_SENSOR_VALUES
//#define SHOW_DEBUG_TEXT
// the following is used to debug and test power management with the help of LEDs that plugged into the sensor connectors.
//#define SHOW_PWR_MGT_LIGHT_SHOW
// the following is used to test and debug reading the sensor values through the MUXes (BlueTooth app can also be used)
//#define SHOW_SENSOR_VALUES_IN_MONITOR

//The following must be commented out in order for the actual program to run; if enabled it will re-config the HC-06 and then sit in a forever loop.
// REMEMBER: THE HC-06 MUST NOT BE CONNECTED !!!!!
//#define BLUETOOTH_RECONFIG_MODULE
// see the "BlueTooth_HC06_Config.h" file for details on how to set your desired values
// give each HC-06 module a different name! This will let you switch the connection and support multiple boxes.
// void BlueToothReConfig(String Name, String Pin, String BaudRate)


// Note Virtuino pins are pre-assigned a datatype: 0..63:float    64..127:string    128..255:integer
// the type conversion from the Bluetooth string is done within the Virtuino code.
// use vfMemoryWrite() vfMemoryRead() for floats
// use viMemoryWrite() viMemoryRead() for integers
// use vsMemoryWrite() vsMemoryRead() for strings
//virtuino pins used for sensors
#define VIRTUINO_PIN_OFFSET_SENSOR_VALUES 0
#define VIRTUINO_PIN_OFFSET_CALIBRATION_POINTS 32
#define VIRTUINO_PIN_OFFSET_INTERNAL_NAME 64
#define VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED 96
#define VIRTUINO_PIN_OFFSET_INTERNAL_NAME_SHARED 104
#define VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED 128
#define VIRTUINO_PIN_OFFSET_CALIBRATION_TRIGGER_SHARED 160
#define VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED 192
//virtuino pins used for system
#define VIRTUINO_PIN_SYSTEM_ACTIVE_SENSOR_GROUP 224
#define VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE 225
#define VIRTUINO_PIN_SYSTEM_TIME_RESERVED_PIN 226
#define VIRTUINO_PIN_SYSTEM_SET_NEW_TIME 227
#define VIRTUINO_PIN_SYSTEM_ARDUINO_SAVING_REQUIRED 228
#define VIRTUINO_PIN_SYSTEM_SAVE_COMMAND 229


unsigned long NextClockDisplay=0; // when timer exceeds this value, display the clock
unsigned long NextClockUpdate=0; // when timer exceeds this value, update the clock value
unsigned long NextPwrMgtAlert=0; // when timer exceeds this value, display alert message (if there is one)
int flag_clock_rollover=0;
unsigned long CurrentMillis=0;
unsigned long PreviousMillis=0;

// we will update the RTC clock whenever the VirtuinoTime changes.
unsigned long VirtuinoTime=0;
unsigned long PrevVirtuinoTime=0;

// If we don't hear anything from Virtuino within four second, then consider it inactive
#define VIRTUINO_INACTIVITY_DELAY 4000
unsigned long VirtuinoSensorGroup=0;
unsigned long prev_VirtuinoSensorGroup=0;

//When should we read the Sensors?
unsigned long SensorsRead=0;
unsigned long SensorsReadNext=0;
// Read the sensors once every second
#define SENSORS_UPDATE_MSEC 1000
unsigned long PriorVirtuinoChangesMade=0;
unsigned long LoopCnt=0;

// STATUS PINS are INPUTS
// ENABLE PINS are OUTPUTS

#define PWR_MGT_ENABLE_MUX30A_PIN 40
#define PWR_MGT_STATUS_MUX30A_PIN 41
#define PWR_MGT_ENABLE_MUX30B_PIN 42
#define PWR_MGT_STATUS_MUX30B_PIN 43

#define PWR_MGT_ENABLE_MUX40A_PIN 44
#define PWR_MGT_STATUS_MUX40A_PIN 45
#define PWR_MGT_ENABLE_MUX40B_PIN 46
#define PWR_MGT_STATUS_MUX40B_PIN 48

#define PWR_MGT_ENABLE_MUX50A_PIN 22
#define PWR_MGT_STATUS_MUX50A_PIN 23
#define PWR_MGT_ENABLE_MUX50B_PIN 24
#define PWR_MGT_STATUS_MUX50B_PIN 25

#define PWR_MGT_ENABLE_MUX60A_PIN 26
#define PWR_MGT_STATUS_MUX60A_PIN 27
#define PWR_MGT_ENABLE_MUX60B_PIN 28
#define PWR_MGT_STATUS_MUX60B_PIN 33

//note: When Virtuino is active, you may want to enable all power management and read from all sensors
typedef struct {
    uint8_t PwrMgt_Active; // flag (1=true,0=false) indicating that this PwrMgt Pin is active (READ from configuration file)
    uint8_t Deactivated;  // flag that indicates the code as deactivated power (should be saved to EEPROM)
    uint8_t EnablePin; // Pin that activates power; predefined based on circuit
    uint8_t StatusPin; // Pin that receives OverCurrent alert (LOW = Over Current triggered); predefined based on circuit
    uint8_t OverCurrentCount; // Count of times over current has been detected... At some point we pass a threshold and disable it
    uint8_t firstSensorIndex; // first sensor index this PwrMgt circuit manages (inclusive)
    uint8_t lastSensorIndex; // last sensor index this PwrMgt circuit manages (inclusive)
    uint8_t dummy; // keeping the structure/data word aligned (avoids bugs, improves efficiency) of subsequent data items.
    unsigned long NextOverCurrentCheck; // just in case we want to give the sensor group one or more tries before permanently disabling
} PwrMgtType;

PwrMgtType PwrMgt[8]; // there will be two Power management chips, each having four circuits for a total of eight "circuits"

typedef struct {
    uint8_t Enabled;  // flag that indicates the sensor is human USER enabled; read from config file, set by Virtuino Phone App.
    uint8_t PwrDisabled;  // flag that indicates the sensor is disabled due to power issues.
    uint8_t SensorType; // 1=hall 2=temp 3=particulate  4=...  5=... 0=unknown
    uint8_t CalibrationFlag; // 255:waiting  value 0..254 indicates a calibration event; expecting values 0, 5, 10, 15 (which indicates the calibration step being set)
    int analogPin; // one of: A15 for U30, A14 for U40, A12 for U50, A13 for U60 (depending on the Mux the sensor is connected to)
    float Calib[4]; // calibration values for: 0mm 5mm 10mm 15mm
    float LastValue; // save the last (raw voltage) value here
    float LastCalibratedValue; // save the last Calibrated value here
    // put strings at end of structures, will often result in faster code
    String InternalLabel; // fixed label A0..A7 B0..B7 C0..C7 D0..D7
    String OtherLabel; // Label assigned by humans
} SensorInfoType;

SensorInfoType Sensors[32];

//
// SETUP
//
void setup() {
  
  // Set Pin modes to control/read Power Managament
  pinMode(PWR_MGT_ENABLE_MUX30A_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX30A_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX30B_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX30B_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX40A_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX40A_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX40B_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX40B_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX50A_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX50A_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX50B_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX50B_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX60A_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX60A_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_ENABLE_MUX60B_PIN, OUTPUT);
  digitalWrite(PWR_MGT_ENABLE_MUX60B_PIN, LOW);  // turn off power
  pinMode(PWR_MGT_STATUS_MUX30A_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX30B_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX40A_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX40B_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX50A_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX50B_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX60A_PIN, INPUT_PULLUP);
  pinMode(PWR_MGT_STATUS_MUX60B_PIN, INPUT_PULLUP);

  // initialize the MUX chips
  MyMux_Setup();
  
  int tmp=0;
  // INITALIZE Power Management Array: There are eight power circuits.
  for(int i=0; i<8; i++)
  {
    PwrMgt[i].PwrMgt_Active = 1; // turn on - default setting
    PwrMgt[i].Deactivated = 0; //NOT Deactivated  - default setting
    PwrMgt[i].EnablePin = 0; // set below
    PwrMgt[i].StatusPin = 0; //set below
    PwrMgt[i].OverCurrentCount = 0;
    // uint8_t firstSensorIndex; // first sensor index this PwrMgt circuit manages (inclusive)
    // uint8_t lastSensorIndex; // last sensor index this PwrMgt circuit manages (inclusive)
    if ( (i%2)==0 ) // the even pwrMgt indices control six hall sensors
    {
      PwrMgt[i].firstSensorIndex = (i/2)*8; // 0, 8, 16, 24
      PwrMgt[i].lastSensorIndex = ((i/2)*8) + 5;  // 5, 13, 21, 29
    }
    else // the odd pwrMgt indices control two independent sensors 
    {
      PwrMgt[i].firstSensorIndex = ((i/2)*8) + 6; // 6, 14, 22, 30
      PwrMgt[i].lastSensorIndex = ((i/2)*8) + 7;  // 7, 15, 23, 31
    }
  }
  // Set pin values into Power Management Array
  // the array order of the MUXes was made to reflect the physical order on the PCB: U40, U30, U60, U50
  PwrMgt[2].EnablePin = PWR_MGT_ENABLE_MUX30A_PIN;
  PwrMgt[2].StatusPin = PWR_MGT_STATUS_MUX30A_PIN;
  PwrMgt[3].EnablePin = PWR_MGT_ENABLE_MUX30B_PIN;
  PwrMgt[3].StatusPin = PWR_MGT_STATUS_MUX30B_PIN;
  PwrMgt[0].EnablePin = PWR_MGT_ENABLE_MUX40B_PIN;
  PwrMgt[0].StatusPin = PWR_MGT_STATUS_MUX40B_PIN;
  PwrMgt[1].EnablePin = PWR_MGT_ENABLE_MUX40A_PIN;
  PwrMgt[1].StatusPin = PWR_MGT_STATUS_MUX40A_PIN;
  PwrMgt[6].EnablePin = PWR_MGT_ENABLE_MUX50A_PIN;
  PwrMgt[6].StatusPin = PWR_MGT_STATUS_MUX50A_PIN;
  PwrMgt[7].EnablePin = PWR_MGT_ENABLE_MUX50B_PIN;
  PwrMgt[7].StatusPin = PWR_MGT_STATUS_MUX50B_PIN;
  PwrMgt[4].EnablePin = PWR_MGT_ENABLE_MUX60A_PIN;
  PwrMgt[4].StatusPin = PWR_MGT_STATUS_MUX60A_PIN;
  PwrMgt[5].EnablePin = PWR_MGT_ENABLE_MUX60B_PIN;
  PwrMgt[5].StatusPin = PWR_MGT_STATUS_MUX60B_PIN;

  //else //THERE IS NO CONDFIG FILE (YET)
  PwrMgt[0].PwrMgt_Active = 1;
  PwrMgt[1].PwrMgt_Active = 1;
  PwrMgt[2].PwrMgt_Active = 1;
  PwrMgt[3].PwrMgt_Active = 1;
  PwrMgt[4].PwrMgt_Active = 1;
  PwrMgt[5].PwrMgt_Active = 1;
  PwrMgt[6].PwrMgt_Active = 1;
  PwrMgt[7].PwrMgt_Active = 1;

  // create sensor info hard-coded without config file
  //This is also a good initialization of the values for the future config file written to the SD card
  // Some of the data won't be put in the config file; some is used to manage the operation
  for(int i=0; i<32; i++)
  {
    Sensors[i].Enabled = false;
    Sensors[i].PwrDisabled = false;
    Sensors[i].CalibrationFlag=255;
    char mux= 'A'+(i/8);
    // the array order of the MUXes was made to reflect the physical order on the PCB: U40 Mux-A, U30 Mux-B, U60 Mux-C, U50 Mux-D
    // These values were set in MyMux.h
    if (mux=='A')
      Sensors[i].analogPin = MY_MUX_U40_ANALOG_IN_1;
    else if (mux=='B')
      Sensors[i].analogPin = MY_MUX_U30_ANALOG_IN_0;
    else if (mux=='C')
      Sensors[i].analogPin = MY_MUX_U60_ANALOG_IN_3;
    else if (mux=='D')
      Sensors[i].analogPin = MY_MUX_U50_ANALOG_IN_2;
    char sen= '0'+(i%8);
    String id = String(mux) + String(sen);
    Sensors[i].InternalLabel=id;
    if ((i%8)<=5)
    {
      Sensors[i].SensorType=1; // 1=hall 2=temp 3=particulate  4=...  5=... 0=unknown
    }
    else // 6, 7
    {
      Sensors[i].SensorType=0; // 1=hall 2=temp 3=particulate  4=...  5=... 0=unknown
    }
    Sensors[i].OtherLabel=" "; // string with a single space
    for(int j=0; j<4; j++)
      Sensors[i].Calib[j]=-i; // calibration values for: 0mm 5mm 10mm 15mm; using negative i value for testing... making sure data changes as we switch screens
    float temp=0.0;
    #ifdef USE_RANDOM_SENSOR_VALUES
      randomSeed(analogRead(0));
      temp =  1.0 * random(1, 500) / 100.0;  // set the initial value for this sensor to a number from 0.01 to 4.99; used for testing
    #endif
    Sensors[i].LastValue = temp;    
  }  

  // Open serial communications and wait for port to open:
#ifdef WAIT_FOR_SERIAL_MONITOR
  Serial.begin(9600);
  // The following loop, waits for the serial monitor to connect (before moving onward)
  while (!Serial) {
    ; // wait for serial port to connect. Needed for native USB port only
  }
#endif

#ifdef BLUETOOTH_RECONFIG_MODULE
  // see the "BlueTooth_HC06_Config.h" file for details on how to set your desired values
  // give each HC-06 module a different name! This will let you switch the connection and support multiple boxes.
  // For the HC-06, the PIN must be four digit numeric.
  // The baudrate parameters supported are: 1=1200, 2=2400, 3=4800, 4=9600, 5=19200, 6=38400, 7=57600, 8=115200
  BlueToothReConfig("OyObs-00", "9006", 7); // last parameter is a single digit that corresponds to a predefined baudrate.
  while (1) {
    Serial.println("In forever loop. Don't forget to change your Serial3.begin(9600);");
    delay(4000);
  }
#endif

#ifdef USE_BLUETOOTH
  // initialize BT serial:
  // If you changed the BlueTooth modules speed, you must change the value below to match!
  //Serial3.begin(9600);
  //Serial3.begin(19200);
  //Serial3.begin(38400);
  Serial3.begin(57600);
  inputBuffer.reserve(400); // reserve 200 bytes for the inputBuffer:
#endif

//#ifdef SHOW_SD_CARD_INFO
  // show this always
  Serial.print("Initializing SD card...");
  //NOTE: If there is no SD-card (or initialization fails), then the code will get stuck forever in this loop
  // TBD: would be better to set a "SD-CARD FAILURE" flag that can be echoed out via BlueTooth interface!
  if (!SD.begin(53)) {
    Serial.println("initialization failed!");
    while (1);
  }
  Serial.println("initialization done.");
//#endif

  // Start the I2C interface (for the real time clock)
  Wire.begin();


/*
 *** test code for verifying SD card functions
  // open the file. note that only one file can be open at a time,
  // so you have to close this one before opening another.
  myFile = SD.open("test.txt", FILE_WRITE);

  // if the file opened okay, write to it:
  if (myFile) {
    Serial.print("Writing to test.txt...");
    myFile.println("testing 1, 2, 3.");
    // close the file:
    myFile.close();
    Serial.println("done.");
  } else {
    // if the file didn't open, print an error:
    Serial.println("error opening test.txt");
  }

  // re-open the file for reading:
  myFile = SD.open("test.txt");
  if (myFile) {
    Serial.println("test.txt:");

    // read from the file until there's nothing else in it:
    while (myFile.available()) {
      Serial.write(myFile.read());
    }
    // close the file:
    myFile.close();
  } else {
    // if the file didn't open, print an error:
    Serial.println("error opening test.txt");
  }
*/

  // Enable power to all (configured) sensor groups
  // at some point, we must read from EEPROM about damaged circuits and have some process to test and reset the flags
  for(int i=0; i<8; i++)
  {
    if ( (PwrMgt[i].PwrMgt_Active == 1) && (PwrMgt[i].Deactivated == 0))
    {
      digitalWrite(PwrMgt[i].EnablePin, HIGH);  // turn power ON
    }
  }

  // set clock with an updated value
  // Setting the clock should be done with a Blue Tooth command (so connecting a PC is not necessary).
  // these two function calls directly set the RTC
  //SetClockDate(24, 3, 10); // two digit year, month, day
  //SetClockTime(16, 40, 45); //4h, minute, second

  // read the Real-time clock
  GetClockDateTime(); //sets our collection of variables for date and time from our real-time clock module
  //Set the unix date time variable based on the value from our real-time clock
  rtc_datetime_unix = uUnixDate(fullYear, month, day, hour, minute, second);
  rtc_timestamp = rtc_datetime_unix.timestamp();
  SetDateTimeString(); // DateTimeString = "YYYY-MM-DD HH:MM:SS"
  // tell virtuino what our date time is...
  viMemoryWrite(VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE, rtc_timestamp); //send to virtuino app... 
  VirtuinoTime = viMemoryRead(VIRTUINO_PIN_SYSTEM_SET_NEW_TIME); //read from virtuino app... if app changes this, then we know we need to update our real-time clock
  PrevVirtuinoTime=0; // we will update the RTC clock whenever the VirtuinoTime changes.

#ifdef DEBUG_CLOCK_RTC_PHONE
  Serial.print("RTC Date Time: ");
  Serial.println(DateTimeString);
  Serial.print("RTC timestamp: ");
  Serial.println(rtc_timestamp);
#endif

  #ifdef USE_BLUETOOTH
    virtuinoRun();    // serial handler (this sends and receives our blue tooth data
  #endif
  VirtuinoSensorGroup=0;
  prev_VirtuinoSensorGroup=-1; // this will force loading of new sensor group as soon as virtuino starts
  //save the sensor group to virtuino
  viMemoryWrite(VIRTUINO_PIN_SYSTEM_ACTIVE_SENSOR_GROUP, VirtuinoSensorGroup);

  //set all known Virtuino variables based on our configuration (that was hopefylly read-in above from the SD card)
  for(int i=0; i<32; i++)
  {
    viMemoryWrite((i+VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED),Sensors[i].Enabled);
    // 24 sensors are expected to be Hall sensors, 8 sensors need to have a type specified
    if ((i%8)>5) // this finds the two independent sensors (6&7) from each mux; must calculate the intended index values 0, 1, 2, 3, 4, 5, 6, 7
      viMemoryWrite( ( ((i/8)*2) + ((i%8)-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED ), Sensors[i].SensorType);
    vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_INTERNAL_NAME),Sensors[i].InternalLabel);
    vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED),Sensors[i].OtherLabel);
    Sensors[i].OtherLabel=" "; // string with a single space (until we get the saved value from the SD card).
    // we do not send calibration settings unless we are on a CALIBRATION screen, and only for eight sensors at a time
    //for(int j=0; j<4; j++)
    //  vfMemoryWrite((?I?+VIRTUINO_PIN_OFFSET_CALIBRATION_POINTS),Sensors[i].Calib[j]); // 4 values x eight sensors at a time
    
    vfMemoryWrite((i+VIRTUINO_PIN_OFFSET_SENSOR_VALUES),Sensors[i].LastValue);
  }  

  // initialize the MUX chips
  //CALLING AGAIN, just in case some library is settting the same pins we are using.
  MyMux_Setup();
}

//
// LOOP
//
unsigned long EightBits=0;
unsigned long prev_EightBits=0;
void loop() {
  
  LoopCnt++; // each time through, add one  used to calculate average time, min time, max time for loop logic

  // BLUETOOTH should always be enabled (unless we changed the system in some big ways)
  #ifdef USE_BLUETOOTH
    virtuinoRun();    // serial handler (this sends and receives our blue tooth data, and sets the VirtuinoActive flag
  #endif

  // Get current milliseconds
  CurrentMillis = millis();
  if (CurrentMillis < PreviousMillis)
    flag_clock_rollover=1;
  PreviousMillis = CurrentMillis; // may want to move this to the loop's end

  //check if Virtuino has been turned off, or no longer active/connected
  if (VirtuinoActive && ((VirtuinoLastMillis+VIRTUINO_INACTIVITY_DELAY)<CurrentMillis)) //VirtuinoLastMillis gets updated continuously when Virtuino is active
    VirtuinoActive=0; // Phone App has gone silent

  // Look for change in "Active Group Sensor", and update Virtuino to reflect that sensor group
  if (VirtuinoActive)
  {
    VirtuinoSensorGroup=viMemoryRead(VIRTUINO_PIN_SYSTEM_ACTIVE_SENSOR_GROUP); // check which group is active
    if (VirtuinoSensorGroup != prev_VirtuinoSensorGroup)
    { //changing sensor group, load data into expected places
      #ifdef SHOW_DEBUG_TEXT
        Serial.print("Changed Sensor Group:");
        Serial.print(prev_VirtuinoSensorGroup);
        Serial.print(" -> ");
        Serial.println(VirtuinoSensorGroup);
      #endif
      prev_VirtuinoSensorGroup = VirtuinoSensorGroup;
      int src_index = VirtuinoSensorGroup * 8;
      for(int i=0; i<8; i++)
      {
        viMemoryWrite((i+VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED),Sensors[src_index+i].Enabled);
        // 24 sensors are expected to be Hall sensors, 8 sensors need to have a type specified
        if ((i%8)>5) // this finds the two independent sensors (6&7) from each mux; must calculate the intended index values 0, 1, 2, 3, 4, 5, 6, 7
        {
          // write values to just the PINs being used in the user interface
          viMemoryWrite( ( ((i%8)-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED ), Sensors[src_index+i].SensorType);
          #ifdef SHOW_DEBUG_TEXT
            Serial.print("update virtuino on sensor type:");
            Serial.print(i);
            Serial.print(" => ");
            Serial.println(Sensors[src_index+i].SensorType);
          #endif        
          //viMemoryWrite( ( (VirtuinoSensorGroup*2) + ((i%8)-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED ), Sensors[src_index+i].SensorType);
        }
        vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_INTERNAL_NAME_SHARED),Sensors[src_index+i].InternalLabel);
        vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED),Sensors[src_index+i].OtherLabel);
        for(int j=0; j<4; j++)
          vfMemoryWrite((i*4+j+VIRTUINO_PIN_OFFSET_CALIBRATION_POINTS),Sensors[src_index+i].Calib[j]); // 4 values x eight sensors at a time
        // we are treating our first eight sensor values as shared (out of laziness to make more changes)
        vfMemoryWrite((i+VIRTUINO_PIN_OFFSET_SENSOR_VALUES),Sensors[src_index+i].LastValue);
      }
    }
  }

  // Any updates to the configuration must be transcribed from the currently active sensor group into the destination sensor's values
  // instead of blindly transfering everything all the time, we only do it after we receive a "setting" virtuino message
  // the VirtuinoSettingUpdate variable is set inside the Virtuino_code.h code when a "setting" command comes from Virtuino.
  // this code can be made more efficient by doing these updates at the point the message is received.
  if(VirtuinoActive && VirtuinoSettingUpdate)
  {
    // Active sensor group indicates which sensors are being updated
    int dest_index = VirtuinoSensorGroup * 8;
    
    //info we need to transcribe:  (a) Sensor Enable/Disable  (b) sensor label/name   (c) calibration (d) sensor type
    for (int i=0;i<8;i++) // eight sensors for currently select mux group
    {
      //(a) Sensor Enable/Disable
      Sensors[dest_index+i].Enabled = viMemoryRead(i+VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED); //read from virtuino app...
      // (b) sensor label/name 
      Sensors[dest_index+i].OtherLabel = vsMemoryRead(i+VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED); //read from virtuino app...
      // (c) calibration - done below
      // (d) sensor type  24 sensors are expected to be Hall sensors, 8 sensors need to have a type specified (last two in each sensor group)
      if (i>=6) // only sensors 6 & 7 have this virtuino widget
      {
        // READ values from the PINs being used in the user interface (not the group).
        Sensors[dest_index+i].SensorType = viMemoryRead( (i-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED);
        //wrong:Sensors[dest_index+i].SensorType = viMemoryRead( (VirtuinoSensorGroup*2) + (i-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED);
        #ifdef SHOW_DEBUG_TEXT
          Serial.print("set sensor type:");
          Serial.print(i);
          Serial.print(" <= ");
          Serial.println(Sensors[dest_index+i].SensorType);
        #endif        
      }
    }
        
    // This block of code manages the Calibration Value Storage
    // Inside the virtuino App, the same 32 floats are being used for each of the four Mux groups 
    // (the above was due to a limitation of number of Variables allowed AND how tedious/complex the Virtuino Screen/Widget creation is).
    // These 32 values are the Calibration points being set by the user for distances of 0mm, 5mm, 10mm, 15mm
    // we are told via V224 which MUX group is "active" 0,1,2,3
    // we are also given a "calibration trigger" event, one for each of the 8 sensors in the currently active MUX group
    // the "calibration trigger" event happens when the Virtuino App updates/re-writes V160..V167 with a value: 0, 5, 10, 15 (sometimes the same value)
    // the most efficient way to find this trigger is to flag it when the Virtuino code records it (done inside the Virtiuno code by setting VirtuinoCalibration)
    if (VirtuinoCalibration)
    {
      // use the flagged index to determine which sensor the calibration data point is for
      // use the value (0,5,10,15) to determine which calibration bin to save the data point to.
      for (int i=0;i<8;i++) // search through all eight sensors for currently select mux group
      {
        if (VirtuinoCalibrationFlags[i]!=255) //sensor's calibration flag has been changed
        {
          int bin = VirtuinoCalibrationFlags[i]/5; // sent values are multiples of five
          if (bin>=0 && bin<=3 && (VirtuinoCalibrationFlags[i]%5==0)) // then save the current sensor value into the indicated bin
          {
            float s = Sensors[dest_index+i].LastValue;
            Sensors[dest_index+i].Calib[bin]=s;
            // write the value to the shared Virtuino variables so the user can see the value that was saved
            // the index is bin (0..3) + 4*(i%8)    i%8 is the sensor for the current mux group being edited in the Virtuino App
            // The virtuino app should only be able to send us trigger events for the current mux group.
            vfMemoryWrite(((i)*4+bin+VIRTUINO_PIN_OFFSET_CALIBRATION_POINTS ), s);
          }
          VirtuinoCalibrationFlags[i]=255;  //reset the flag
        }
      }
      VirtuinoCalibration=false;
    }
    VirtuinoSettingUpdate=false;
  }

  //Is it time to read the sensors?
  if ( (CurrentMillis > SensorsReadNext) || flag_clock_rollover)
  {
    SensorsReadNext = CurrentMillis + SENSORS_UPDATE_MSEC;

    // this code is used for debugging when we don't have our sensor system at hand
    #ifdef USE_RANDOM_SENSOR_VALUES
      for(int i=0;i<32;i++)
      {
        Sensors[i].LastValue += (1.0 * random(1, 40) / 100.0) -0.2;  // add  a random +/- 0.2 from the initial value
        if (Sensors[i].LastValue>5.0) Sensors[i].LastValue=5.0;
        else if (Sensors[i].LastValue<0.0) Sensors[i].LastValue=0.0;
      } 
    #endif
    // the code block below SHOULD be used when we are not using the above USE_RANDOM_SENSOR_VALUES
    #ifdef READ_SENSOR_VALUES
    // Read the actual Sensors
    // All the sensors are attached to MUXes, which need the MUX address to be set. 
    // The same address lines are shared by all the MUXes; instead of setting the address for each sensor, it is more efficient to set it for each address and read all the MUXes.
    for(int a=0;a<8;a++) // the address
    {
      MyMux_SetAddress(a);
      vDelay(5); //give the Muxes five milliseconds (after the address change) to stabalize the signal to the analog pins.
      for(int m=0;m<4;m++) // the mux
      {
        int sensor_index = 8*m + a; // index value 0..31
        if ( !Sensors[sensor_index].Enabled ) // is the sensor NOT enabled?
          Sensors[sensor_index].LastValue=-1.0; //flag that sensor is not enabled
        else if ( Sensors[sensor_index].PwrDisabled ) // has power been disabled
          Sensors[sensor_index].LastValue=-2.0; //flag that sensor has been disabled due to power management issues
        else // read the sensor
        {
          int val;
          // this statement may not work: analogRead(Sensors[sensor_index].analogPin)
          // I think I read somewhere that the analog pins cannot be certain types of variables
          if (m==0)
            val = analogRead(A14);  // mux A U40
          else if (m==1)
            val = analogRead(A15);  // mux B U30 
          else if (m==2)
            val = analogRead(A13);  // mux C U60 
          else //if (m==3)
            val = analogRead(A12);  // mux D U50 
          Sensors[sensor_index].LastValue = (5.0 / 1024.0) * val;
          //Sensors[sensor_index].LastValue = (5.0 / 1024.0) * analogRead(Sensors[sensor_index].analogPin); //our voltage
          // call code to get calibrated value
          vDelay(5);  // Arduino ADC needs a delay between successive reads
        }
      }
    }
    #endif

    //After Reading the Sensors, update the value sent to Virtuino
    // We can improve efficiency by only doing this IF the Virtuino App is active. If its not active/connected, then this is a waste of time.
    if (VirtuinoActive)
    {
      int src_index = VirtuinoSensorGroup * 8;
      for(int i=0;i<32;i++)
      {
        // when Virtuino sensor group is anything other than sensor group = 0, 
        // we must send the current group's values in the first group's values (VirtuinoSensorGroup=0)
        // this would mess up the "all sensor" screen except we set the "active" sensor group on that screen to group 0
        if (VirtuinoSensorGroup && i<8) 
          vfMemoryWrite((i+VIRTUINO_PIN_OFFSET_SENSOR_VALUES), Sensors[src_index+i].LastValue);
        else
          vfMemoryWrite((i+VIRTUINO_PIN_OFFSET_SENSOR_VALUES), Sensors[i].LastValue);
      }
    }
  }

  // alert Virtuino about config has changed (if VirtuinoActive)
  if (VirtuinoActive && VirtuinoChangesMade && !PriorVirtuinoChangesMade )
  {
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_ARDUINO_SAVING_REQUIRED , 1);   // this will make the words "not saved" appear next to the save button
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_SAVE_COMMAND , 0); //this will make the save button change to RED
    PriorVirtuinoChangesMade = 1;
  }
  // check if the human user has told us to save our config & calibration via Virtuino App (only if it is active)
  if ( VirtuinoActive && viMemoryRead(VIRTUINO_PIN_SYSTEM_SAVE_COMMAND) )
  {
    // call the functions to save our config and calibration data to SD card
    // ...
    // once we have saved our data, reset the Virtuino App System screen
    VirtuinoChangesMade=0;
    PriorVirtuinoChangesMade=0;
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_ARDUINO_SAVING_REQUIRED , 0); // this will make the words "saved" appear next to the save button
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_SAVE_COMMAND , 1); //this will make the save button change to Green
  }
 
  // get Clock's Date & Time (about once a second)
  if ((CurrentMillis > NextClockUpdate) || flag_clock_rollover)
  {  
    NextClockUpdate = CurrentMillis + CLOCK_UPDATE_MSEC;
    GetClockDateTime(); // this loads the RTC's clock value into our variables (year, month, day, hour, minute, second)

    if (VirtuinoActive) // only check if clock update is necessary when Virtuino App is active
    {
      VirtuinoTime = viMemoryRead(VIRTUINO_PIN_SYSTEM_SET_NEW_TIME); //read from virtuino app... if app changes this, then we know we need to update our real-time clock
      #ifdef DEBUG_CLOCK_RTC_PHONE
        Serial.print("Previous VirtuinoTime timestamp: ");
        Serial.println(PrevVirtuinoTime);
        Serial.print("         VirtuinoTime timestamp: ");
        Serial.println(VirtuinoTime);
      #endif
      if (PrevVirtuinoTime != VirtuinoTime)
      {
        PrevVirtuinoTime = VirtuinoTime;
        uUnixDate tmp_unix_date = uUnixDate(VirtuinoTime);
        // these two function calls directly set the RTC
        SetClockDate((tmp_unix_date.year()-2000), tmp_unix_date.month(), tmp_unix_date.day()); // two digit year, month, day
        SetClockTime(tmp_unix_date.hour(), tmp_unix_date.minute(), tmp_unix_date.second()); //hour, minute, second      
        GetClockDateTime();
        rtc_datetime_unix = uUnixDate(fullYear, month, day, hour, minute, second);
        rtc_timestamp = rtc_datetime_unix.timestamp();
        viMemoryWrite(VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE, rtc_timestamp); //send (new) time to virtuino app... 
      }
    }
    // Show Clock's Date & Time
    if ((CurrentMillis > NextClockDisplay) || flag_clock_rollover)
    { 
      NextClockDisplay = CurrentMillis + CLOCK_DISPLAY_MSEC;
      //Set the unix date time variable based on the value from our real-time clock
      rtc_datetime_unix = uUnixDate(fullYear, month, day, hour, minute, second);
      rtc_timestamp = rtc_datetime_unix.timestamp();
      //SetDateTimeString(); // DateTimeString = "YYYY-MM-DD HH:MM:SS"
      // tell virtuino what our date time is...
      if (VirtuinoActive)
        viMemoryWrite(VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE, rtc_timestamp); //send to virtuino app... 
      #ifdef SHOW_CLOCK_IN_MONITOR
        PrintClockDateTime();
      #endif
      Serial.println();
      #ifdef DEBUG_CLOCK_RTC_PHONE
        Serial.print("RTC timestamp: ");
        Serial.println(rtc_timestamp);
        // Note: I could not get Virtuino to send the variable that was showing the real-time being continuously updated.
        // Hence the manual setting of a time, and then the button to send it to Arduino.
        uint32_t tmp_phone = viMemoryRead(VIRTUINO_PIN_SYSTEM_SET_NEW_TIME);
        uint32_t tmp_phone2 = viMemoryRead(VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE); // this should be our rtc unix time
        Serial.print("Phone Clock: ");
        Serial.println(tmp_phone);
        Serial.print("SET Phone Clock: ");
        Serial.println(tmp_phone2);
      #endif
    }
  }

  // List All Power management groups flagging issues (if enabled via SHOW_PWR_MGT_ALERTS)
  // after the delay PWR_MGT_CHECK_STATUS_MSEC, re-enable Power to disabled groups (if not exceeding re-try attempts)
  if ((CurrentMillis > NextPwrMgtAlert) || flag_clock_rollover)
  {   
    NextPwrMgtAlert = CurrentMillis + PWR_MGT_CHECK_STATUS_MSEC;
    for(int i=0; i<8; i++)
    {
      if ( (PwrMgt[i].PwrMgt_Active == 1) && (PwrMgt[i].Deactivated == 1) && (PwrMgt[i].OverCurrentCount <=5) )
      {
        #ifdef SHOW_PWR_MGT_ALERTS
        Serial.print("Sensor Group ");
        Serial.print(i, DEC);
        Serial.print(" is ");
        if (PwrMgt[i].OverCurrentCount==5)
        {
          Serial.print(" PERMANENTLY");
          PwrMgt[i].OverCurrentCount++;
        }
        Serial.print(" disabled.  It has triggered ");
        Serial.print(PwrMgt[i].OverCurrentCount, DEC);
        Serial.println(" times.");
        #endif
        
        if (PwrMgt[i].OverCurrentCount<5)
        {
          PwrMgt[i].Deactivated=0;
          digitalWrite(PwrMgt[i].EnablePin, HIGH);  // turn power back ON
        }
        else
        {
          // Increment OverCurrentCount to 6 
          // Set each sensor this pwrMGT manages to off
          // uint8_t Enabled;  // flag that indicates the sensor is human USER enabled; read from config file, set by Virtuino Phone App.
          // uint8_t PwrDisabled;  // flag that indicates the sensor is disabled due to power issues.
        }
      }
    }
  }

  #ifdef SHOW_PWR_MGT_LIGHT_SHOW
    // shifting 4 will decrease speed of flashing lights, shift more to slow down more, shift less to speed up
    unsigned long BitFlags = 255; // create a bit pattern checked against LoopCnt that will be used to turn LEDs on and off.
    BitFlags <<= 13;
    EightBits = (LoopCnt & BitFlags) >> 13;
    if (EightBits != prev_EightBits)
    {
      prev_EightBits = EightBits;
      int oneBit = 1;
      for (int i=0; i<8; i++)
      {
        if (EightBits & oneBit)
        { //turn on power
          PwrMgt[i].PwrMgt_Active = 1; 
          digitalWrite(PwrMgt[i].EnablePin, HIGH);  // turn on power
        }
        else //turn off power
        {
          PwrMgt[i].PwrMgt_Active = 1; 
          digitalWrite(PwrMgt[i].EnablePin, LOW);  // turn off power
        }   
        oneBit <<= 1; // shift left one bit 
      }
    }
  #endif

  // loop through all (active) power managament groups looking for overcurrent flags (and disable group if triggered).
  for(int i=0; i<8; i++)
  {
    #ifdef SHOW_PWR_MGT_ALERTS
      if ( (PwrMgt[i].PwrMgt_Active == 1) && ( digitalRead(PwrMgt[i].StatusPin) == LOW)  )
      {
        Serial.print(" Overcurrent on # ");
        Serial.println(i, DEC);
      }
    #endif
    if ( (PwrMgt[i].PwrMgt_Active == 1) && (PwrMgt[i].Deactivated == 0))
    {
      if ( digitalRead(PwrMgt[i].StatusPin) == LOW) 
      { // We have an overcurrent situation
        // disable power to sensor group
        digitalWrite(PwrMgt[i].EnablePin, LOW);  // turn off power
        PwrMgt[i].OverCurrentCount++; // increment count of over current
        PwrMgt[i].Deactivated = 1; //tell code we have deactivated sensor group
      }
    }
  }

  flag_clock_rollover=0;
} //end of loop()
