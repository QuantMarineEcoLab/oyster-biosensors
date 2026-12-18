// Each build may be different.  Look at Options.h for more detail.
#include "Options.h"

#include "Arduino.h"
#include <DS3231.h>
#include <Wire.h>
#include <SPI.h>
//#include <SD.h>  changing to a different SD card library in order to get the rename function and long filenames
// see MySDcard.h

// Mux.h is a library we installed... Analog-Digital-Multiplexers version 3.0 
// https://github.com/stechio/arduino-ad-mux-lib  (includes the CD74HC4051)
// We can "direct code" our use of the Muxes (skip the library below)... it will be more efficient and may be easier with the array approach
//#include "Mux.h"
#include "uUnixDate.h"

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
#define VIRTUINO_PIN_SYSTEM_SET_NEW_TIME 227
#define VIRTUINO_PIN_SYSTEM_ARDUINO_SAVING_REQUIRED 228
#define VIRTUINO_PIN_SYSTEM_SAVE_COMMAND 229
//V231: integer (from PhoneApp), command to stop writing data to SD
#define VIRTUINO_PIN_SYSTEM_ENABLE_SDCARD_WRITING 231
#define VIRTUINO_PIN_SYSTEM_SDLINE_COUNT 232
#define VIRTUINO_PIN_SYSTEM_SENSOR_POLLING_SECONDS 233
#define VIRTUINO_PIN_SYSTEM_SD_STATUS 234
#define VIRTUINO_PIN_SYSTEM_SDCONFIRM 235
#define VIRTUINO_PIN_SYSTEM_BATTERY_VOLTAGE 240
#define VIRTUINO_PIN_SYSTEM_BOX_TEMPERATURE 241

#include "ClockFunctions.h"
// read the comments in the "Virtuino_Code.h" to understand how the BlueTooth data works
#include "Virtuino_Code.h"
#include "BlueTooth_HC06_Config.h"
#include "MyMux.h"
#include "MySDcard.h"
#include "LMT87.h"

File myFile; // sd-card file
uUnixDate rtc_datetime_unix;
uint32_t rtc_timestamp;

#define CLOCK_DISPLAY_MSEC 2000
#define CLOCK_UPDATE_MSEC 1000

// Q: How often do we need to check for shorts?  A: Continuously, as fast as our loop time allows.
//PwrMgt boards will try to limit current.  We spec'd two different chips... the one we are using flags 500milliAmps, but allows 1Amp
//next revision should use the other chip that flags 250 milliAmps, yet allowing 500 milliAmps.
// PWR_MGT_CHECK_STATUS_MSEC will re-evaluate shorts after this amount of time; it will re-enable the power, but only will tru five times.
#define PWR_MGT_CHECK_STATUS_MSEC 2000

//To DISABLE BT, comment out next line. However, BT is now a required element.
#define USE_BLUETOOTH

// *************  !!!!!!!!!!!!!!! *******************
// ONE of the next two defines MUST be active (READ_SENSOR_VALUES or USE_RANDOM_SENSOR_VALUES)
#define READ_SENSOR_VALUES
//#define USE_RANDOM_SENSOR_VALUES
// *************  !!!!!!!!!!!!!!! *******************

//Comment these out to suppress the referenced functionality (like displaying something in the serial monitor)
// the following is helpful for testing our code when connected to a PC. COMMENT IT OUT FOR OFF-LINE USE !!!
//#define WAIT_FOR_SERIAL_MONITOR

// output info about power management issues/activations/deactivations (every PWR_MGT_CHECK_STATUS_MSEC)
//#define SHOW_PWR_MGT_ALERTS
//show sd card info, comment out to hide sd card info
//#define SHOW_SD_CARD_INFO
//show clock output (every CLOCK_DISPLAY_MSEC)
//#define SHOW_CLOCK_IN_MONITOR
//show clock output (every CLOCK_DISPLAY_MSEC)
//#define DEBUG_CLOCK_RTC_PHONE

//#define SHOW_DEBUG_TEXT
//#define SHOW_DEBUG_A8_A9
// the following is used to debug and test power management with the help of LEDs that plugged into the sensor connectors.
//#define SHOW_PWR_MGT_LIGHT_SHOW
// the following is used to test and debug reading the sensor values through the MUXes (BlueTooth app can also be used)
//#define SHOW_SENSOR_VALUES_IN_MONITOR
//#define SHOW_DEBUG_SDCARD
// see the "BlueTooth_HC06_Config.h" file for details on how to set your desired values
// give each HC-06 module a different name! This will let you switch the connection and support multiple boxes.
// void BlueToothReConfig(String Name, String Pin, String BaudRate)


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
unsigned long SensorsSaveNext=0;
// Read the sensors once every second -- we may not save to the SD card at this rate, but it is nice to see the phone updated every second.
#define SENSORS_UPDATE_MSEC 1000
unsigned long PriorVirtuinoChangesMade=0;
unsigned long LoopCnt=0;
int prev_enable_SDcard=0;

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
    uint8_t PwrMgt_Active; // flag (1=true,0=false) indicating that this PwrMgt Pin is active (READ from configuration file) <-TBD
    uint8_t Deactivated;  // flag that indicates the code has deactivated power (should be saved to EEPROM)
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
    int LastValueInt; // the 12-bit integer read from the ADC
    float Calib[4]; // calibration values for: 0mm 5mm 10mm 15mm
    float LastValue; // save the last (raw voltage) value here
    float LastCalibratedValue; // save the last Calibrated value here
    // put strings at end of structures, will often result in faster code
    char InternalLabel[4]; // fixed label A0..A7 B0..B7 C0..C7 D0..D7
    char OtherLabel[16]; // Label assigned by humans
} SensorInfoType;

SensorInfoType Sensors[32];

int SerialMonitorActive=0;
unsigned long FileRowCnt=0;
unsigned long PollingSeconds=15; // fifteen seconds

// the "-411.0" represents the "not configured" configuration.
float LMT87_temp = -411.0;
float battery_voltage = -411.0;

// ***************************************************************************************************************************
// enable/disable the power management pins for sensor groups with "any sensors active (enable)" or "all sensors inactive (disable)"
//   Check if power has been disabled, and if so, then keep it disabled.  
//   ^-- A system re-boot will be the only way to reset the power management (and if there is a problem, it will quickly disable power to the sensor group with the issue).
// called at various points: (a) end of setup, (b) after config file save
void EnableDisablePower_ForSensorGroups()
{
  for(int p=0; p<8; p++)
  {
    // comment out the following if you want the power to stay off if it has been deactivated (do not enable power until there is a hard system reset).
    PwrMgt[p].Deactivated = 0; //SET to NOT Deactivated - Allow user to to swap sensor cables without opening the Box to press the Arduino reset button (or unplugging, re-plugging the batteries).
    // if power has NOT been deactivated, then check if any sensors are configured on.
    if (PwrMgt[p].Deactivated == 0)
    {
      PwrMgt[p].OverCurrentCount = 0;
      PwrMgt[p].NextOverCurrentCheck = 0;
      int cnt_ActiveSensors = 0;
      for (int s=PwrMgt[p].firstSensorIndex; s<=PwrMgt[p].lastSensorIndex; s++)
      {
        if (Sensors[s].Enabled)
          cnt_ActiveSensors++;
      }
      if (cnt_ActiveSensors > 0) //enable power management
      {
        PwrMgt[p].PwrMgt_Active = 1; // turn ON - some sensors are active.
        digitalWrite(PwrMgt[p].EnablePin, HIGH);  // turn power ON
        for (int s=PwrMgt[p].firstSensorIndex; s<=PwrMgt[p].lastSensorIndex; s++)
          Sensors[s].PwrDisabled = 0;
      }
      else
      {
        PwrMgt[p].PwrMgt_Active = 0; // turn OFF - no sensors in this group are active, leave power off
        digitalWrite(PwrMgt[p].EnablePin, LOW);  // turn power ON
        for (int s=PwrMgt[p].firstSensorIndex; s<=PwrMgt[p].lastSensorIndex; s++)
          Sensors[s].PwrDisabled = 1;
      }
    }
  }
}
// ***************************************************************************************************************************
void Save_ConfigCalib()
{
  SensorsSaveNext=0;
  if (!SDcard_Ready)
    return; // nothing to do if SD card reader is not ready

  //A0;Active;SensorType;entered label;4.21;3.88;3.21;2.97;
  //A1;x;;<empty string>;-1;-1;-1;-1;
  //…
  //D7;x;;;-1;-1;-1;-1;

  //first, rename existing config file (if one exists)
  if (sd.exists(F("config.txt")))
  {
    GetClockDateTime(); //collect new data from the clock so the prefix is accurate
    SetDateTimePrefix(); // sets global string DateTimeString_Prefix
    SDcard_BackUpFile("config.txt", DateTimeString_Prefix);
  }
  
  if (file.open("config.txt", O_WRONLY  | O_CREAT))
  {
    char config_out[100];

    // save the update rate to the SDcard (in seconds)
    strcpy(config_out, "P=");
    PollingSeconds = viMemoryRead(VIRTUINO_PIN_SYSTEM_SENSOR_POLLING_SECONDS);
    strcat(config_out, String(PollingSeconds).c_str());
    strcat(config_out,";");
    file.println(config_out);
    #ifdef SHOW_DEBUG_SDCARD
      Serial.println(config_out);
    #endif
    
    // save config and calibration data from each sensor
    //A0;Active;SensorType;entered label;4.21;3.88;3.21;2.97;
    for(int i=0; i<32; i++)
    {
      //strcpy(config_out, Sensors[i].InternalLabel.c_str());
      strcpy(config_out, Sensors[i].InternalLabel);
      strcat(config_out,";");
      if (Sensors[i].Enabled)
        strcat(config_out,"Active;");
      else
        strcat(config_out,"X;");
      strcat(config_out, String(Sensors[i].SensorType).c_str());
      strcat(config_out,";");
      strcat(config_out, Sensors[i].OtherLabel);
      strcat(config_out,";");
      strcat(config_out, String(Sensors[i].Calib[0]).c_str());
      strcat(config_out,";");
      strcat(config_out, String(Sensors[i].Calib[1]).c_str());
      strcat(config_out,";");
      strcat(config_out, String(Sensors[i].Calib[2]).c_str());
      strcat(config_out,";");
      strcat(config_out, String(Sensors[i].Calib[3]).c_str());
      strcat(config_out,";");
      file.println(config_out);
      #ifdef SHOW_DEBUG_SDCARD
        Serial.print(i);
        Serial.print(": ");
        Serial.println(config_out);
      #endif
    }
    file.close();
    vsMemoryWrite(255,F("Config Saved."));
  }
  else // open failed
  {
    vsMemoryWrite(255,F("ERROR: Config not saved."));
    if (SerialMonitorActive)
    {
      Serial.println(F("Saving (new) config.txt file failed."));
    }
  }
  //Whenever we save the config file...
  // enable/disable the power management pins for sensor groups with "any sensors active (enable)" or "all sensors inactive (disable)"
  EnableDisablePower_ForSensorGroups();
}
// ***************************************************************************************************************************
void Save_Data()
{
  if (!SDcard_Ready)
  {
    vsMemoryWrite(255,F("SDcard not Ready."));
    return; // nothing to do if SD card reader is not ready
  }
  
  // save voltage data from each sensor
  //unix_time;4.23;2.12;2.42;...;
  if (file.open("data.txt", O_WRONLY  | O_CREAT | O_APPEND))
  {
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_SDCONFIRM,1);
    //Serial.println("Text File Opened");
    char data_out[512];
    data_out[0]=0;
    //output time stamp in first collumn
    strcpy(data_out,String(rtc_timestamp).c_str());
    strcat(data_out,"\t");
    
    #ifdef BATTERY_VOLTAGE_ON_A8
      strcat(data_out,String(battery_voltage).c_str());
      strcat(data_out,"\t");
    #endif
    #ifdef TEMPERATURE_ON_A9
      strcat(data_out,String(LMT87_temp).c_str());
      strcat(data_out,"\t");
    #endif

    // sensor data columns
    for(int i=0; i<32; i++)
    {
      if (Sensors[i].Enabled)
      {
        strcat(data_out,String(Sensors[i].LastValue).c_str());
        strcat(data_out,"\t");
      }
    }
    file.println(data_out);
    #ifdef SHOW_DEBUG_SDCARD
      Serial.println(data_out);
    #endif
    file.close();
    FileRowCnt++;
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_SDLINE_COUNT,FileRowCnt);
    //vsMemoryWrite(255,"Row Saved.");
  }
  else // open failed
  {
    vsMemoryWrite(255,F("Open Failed."));
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_SDCONFIRM,0);
    if (SerialMonitorActive)
      Serial.println(F("Saving (new) data.txt file failed."));
  }
}
// ***************************************************************************************************************************
void Create_Header()
{
  if (!SDcard_Ready)
  {
    vsMemoryWrite(255,F("ERROR: SD-card not ready."));
    return; // nothing to do if SD card reader is not ready
  }
  
  if (sd.exists(F("data.txt")))
  {
    GetClockDateTime(); //collect new data from the clock so the prefix is accurate
    SetDateTimePrefix(); // sets global string DateTimeString_Prefix
    SDcard_BackUpFile(F("data.txt"), DateTimeString_Prefix);
  }
  // save voltage data from each sensor
  //unix_time;4.23;2.12;2.42;...;
  //char InternalLabel[4]; // fixed label A0..A7 B0..B7 C0..C7 D0..D7
  //char OtherLabel[16]; // Label assigned by humans
  if (file.open("data.txt", O_WRONLY  | O_CREAT | O_APPEND))
  {
    char data_out[512];
    data_out[0]=0;
    //output time stamp in first collumn
    strcpy(data_out,"Unix Time");
    strcat(data_out,"\t");
    #ifdef BATTERY_VOLTAGE_ON_A8
      strcat(data_out,"B-Volts");
      strcat(data_out,"\t");
    #endif
    #ifdef TEMPERATURE_ON_A9
      strcat(data_out,"BoxTemp");
      strcat(data_out,"\t");
    #endif

    // data column headers
    for(int i=0; i<32; i++)
    {
      if (Sensors[i].Enabled){
        strcat(data_out,String(Sensors[i].InternalLabel).c_str());
        strcat(data_out,"-");
        strcat(data_out,String(Sensors[i].OtherLabel).c_str());
        strcat(data_out,"\t");
      }
    }
    file.println(data_out);
    #ifdef SHOW_DEBUG_SDCARD
      Serial.println(data_out);
    #endif
    file.close();
    FileRowCnt=0; // reset row count;
    SensorsSaveNext=0;
  }
  else // open failed
  {
    if (SerialMonitorActive)
      Serial.println(F("Creating Header Row file failed."));
  }
}
// ***************************************************************************************************************************
void Read_ConfigCalib()
{
  if (!SDcard_Ready)
    return; // nothing to do if SD card reader is not ready

  //A0;Active;SensorType;entered label;4.21;3.88;3.21;2.97;
  //A1;x;;<empty string>;-1;-1;-1;-1;
  //…
  //D7;x;;;-1;-1;-1;-1;
  if (!sd.exists(F("config.txt")))
  {
    Serial.println(F("config.txt does not exist yet."));
    return;
  }  
  // COLLECT config and calibration data FOR each sensor
  //https://cplusplus.com/reference/cstring/strtok/
  if (file.open("config.txt", O_RDONLY ))
  {
    char line[100];
    char * str;

    while (file.available()) 
    {
      int n = file.fgets(line, sizeof(line));
      if (n <= 0)
         Serial.println(F("fgets failed"));
      else if (line[n - 1] != '\n' && n == (sizeof(line) - 1))
         Serial.println(F("line too long"));
      else  // Parse our data
      {
        int mux = line[0];
        if (mux=='P') // P=#; the update rate to the SDcard (in seconds)
        {
          Serial.print(F("Parsing: "));
          Serial.println(line);
          str = &line[2];
          // P=###;
          str = strtok(str, ";");
          if (!str) continue; // if zero is returned the line is done, so skip processing line and continue reading file
          PollingSeconds= strtod(str, nullptr); 
          Serial.print(F("PollingSeconds="));
          Serial.println(PollingSeconds);
          if (PollingSeconds<1 || PollingSeconds>3600)
            PollingSeconds=15; // set to default of 15 seconds
          viMemoryWrite(VIRTUINO_PIN_SYSTEM_SENSOR_POLLING_SECONDS,PollingSeconds);
          continue; // we are done with this config line.
        }
        else if (mux>='A' || mux<='D')
        {
          mux -= 'A'; // turn into a number from 0..3
          int sensor = line[1] - '0';
          if (sensor>=0 && sensor<=7)
          {
            int index = mux*8+sensor;
            if (line[2] == ';') // assume we have a valid line and process the rest
            {
              str = line; 
              //A0;Active;SensorType;entered label;4.21;3.88;3.21;2.97;
              str = strtok(str, ";"); //str points at start of string, something like "A0" and string terminator (0) has relaced the ";"
              if (!str) continue; // if zero is returned the line is done, so skip processing line and continue reading file

              // Subsequent calls to strtok expects a null pointer.
              str = strtok(nullptr, ";"); // Active or X not active
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              if (strcmp(str,"Active")==0)      
                Sensors[index].Enabled = 1;
              else
                Sensors[index].Enabled = 0;

              // Subsequent calls to strtok expects a null pointer.
              str = strtok(nullptr, ";"); // SensorType
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              Sensors[index].SensorType = strtol(str, nullptr, 0);

              // Subsequent calls to strtok expects a null pointer.
              str = strtok(nullptr, ";"); // entered label
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              strncpy(Sensors[index].OtherLabel, str, 15); 
              Sensors[index].OtherLabel[15]=0; // ensure we have a NULL terminator at end

              // Subsequent calls to strtok expects a null pointer.
              str = strtok(nullptr, ";"); // Calibration data
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              Sensors[index].Calib[0]= (float) strtod(str, nullptr); 
              str = strtok(nullptr, ";"); // Calibration data
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              Sensors[index].Calib[1]= (float) strtod(str, nullptr); 
              str = strtok(nullptr, ";"); // Calibration data
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              Sensors[index].Calib[2]= (float) strtod(str, nullptr); 
              str = strtok(nullptr, ";"); // Calibration data
              if (!str) continue;  // if zero is returned the line is done, so skip processing line and continue reading file
              Sensors[index].Calib[3]= (float) strtod(str, nullptr); 

              // that is all the data we expect, so stop processing line
            }
          }
        }
      }
    }
    file.close();
    Serial.println(F("Done parsing config.txt"));
  }
  else // open failed
  {
    if (SerialMonitorActive)
      Serial.println(F("Reading config.txt file failed."));
  }
}
// ***************************************************************************************************************************
void setup()
{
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

  // set pin modes for battery and temp sensor
  pinMode(A8, INPUT);
  pinMode(A9, INPUT);

  // initialize the MUX chips
  MyMux_Setup();

  // initialize the SD card;  sets a global SDcard_Ready to indicate of SD card is "good to go"
// TBD: use SDcard_Ready as a "SD-CARD FAILURE" flag that can be echoed out via BlueTooth interface!
  MySDcard_Setup();
  prev_enable_SDcard=SDcard_Ready;
  
  // INITALIZE Power Management Array: There are eight power circuits.
  for(int i=0; i<8; i++)
  {
    PwrMgt[i].PwrMgt_Active = 0; // turn OFF - default setting
    PwrMgt[i].Deactivated = 0; //NOT Deactivated  - default setting
    PwrMgt[i].EnablePin = 0; // Arduino Pin that controls enable/disable; set below
    PwrMgt[i].StatusPin = 0; // Arduino Pin for reading status; set below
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
  // These are hard-wired based on our circuit board. Check the Mega pin usage spreadsheet for details.
  // the array order of the MUXes was made to reflect the physical order on the PCB: U40, U30, U60, U50
  //U40
  PwrMgt[0].EnablePin = PWR_MGT_ENABLE_MUX40B_PIN;
  PwrMgt[0].StatusPin = PWR_MGT_STATUS_MUX40B_PIN;
  PwrMgt[1].EnablePin = PWR_MGT_ENABLE_MUX40A_PIN;
  PwrMgt[1].StatusPin = PWR_MGT_STATUS_MUX40A_PIN;
  //U30
  PwrMgt[2].EnablePin = PWR_MGT_ENABLE_MUX30A_PIN;
  PwrMgt[2].StatusPin = PWR_MGT_STATUS_MUX30A_PIN;
  PwrMgt[3].EnablePin = PWR_MGT_ENABLE_MUX30B_PIN;
  PwrMgt[3].StatusPin = PWR_MGT_STATUS_MUX30B_PIN;
  //U60
  PwrMgt[4].EnablePin = PWR_MGT_ENABLE_MUX60A_PIN;
  PwrMgt[4].StatusPin = PWR_MGT_STATUS_MUX60A_PIN;
  PwrMgt[5].EnablePin = PWR_MGT_ENABLE_MUX60B_PIN;
  PwrMgt[5].StatusPin = PWR_MGT_STATUS_MUX60B_PIN;
  //U50
  PwrMgt[6].EnablePin = PWR_MGT_ENABLE_MUX50A_PIN;
  PwrMgt[6].StatusPin = PWR_MGT_STATUS_MUX50A_PIN;
  PwrMgt[7].EnablePin = PWR_MGT_ENABLE_MUX50B_PIN;
  PwrMgt[7].StatusPin = PWR_MGT_STATUS_MUX50B_PIN;

  // INITIALIZE sensor info... sensors disabled until we find out otherwise from config file
  //This is also a good initialization of the values for the future config file written to the SD card
  // Some of the data won't be put in the config file; some is used internally to manage operation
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
    Sensors[i].InternalLabel[0]=mux;
    Sensors[i].InternalLabel[1]=sen;
    Sensors[i].InternalLabel[2]=0; //string terminator
    
    if ((i%8)<=5)
    {
      Sensors[i].SensorType=1; // 1=hall 2=temp 3=particulate  4=...  5=... 0=unknown
    }
    else // 6, 7
    {
      Sensors[i].SensorType=0; // 1=hall 2=temp 3=particulate  4=...  5=... 0=unknown
    }
    Sensors[i].OtherLabel[0]=' '; // string with a single space
    Sensors[i].OtherLabel[1]=0; //string terminator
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
  Serial.begin(115200);
  SerialMonitorActive=0;
//  Serial.begin(9600);

#ifdef BLUETOOTH_RECONFIG_MODULE
  // see the "BlueTooth_HC06_Config.h" file for details on how to set your desired values
  // give each HC-06 module a different name! This will let you switch the connection and support multiple boxes.
  // For the HC-06, the PIN must be four digit numeric.
  // The baudrate parameters supported are: 1=1200, 2=2400, 3=4800, 4=9600, 5=19200, 6=38400, 7=57600, 8=115200
  BlueToothReConfig("OyObs-02", "9006", 8); // ID, password, last parameter is a single digit that corresponds to a predefined baudrate.
  while (1) {
    Serial.println(F("In forever loop. Don't forget to change your baud rate;"));
    delay(4000);
  }
#endif

#ifdef USE_BLUETOOTH
  // initialize BT serial:
  // If you changed the BlueTooth modules speed, you must change the value below to match!
  //Serial3.begin(9600);
  //Serial3.begin(19200);
  //Serial3.begin(38400);
  Serial3.begin(115200);
  inputBuffer.reserve(400); // reserve 400 bytes for the inputBuffer for Virtuino
#endif

  SerialMonitorActive=1;
  vsMemoryWrite(255,F("Checking on Monitor..."));
  vDelay(2000);
#ifdef WAIT_FOR_SERIAL_MONITOR
  unsigned long tmp_time=millis();
  vsMemoryWrite(255,F("Waiting 10sec on Monitor..."));
  //vDelay(2000);
  // The following loop, waits for the serial monitor to connect (before moving onward)
  while (!Serial) 
  { // wait for serial port to connect. Needed for native USB port only
    if (millis() > (tmp_time+10000))
    {
      SerialMonitorActive=0;
      vsMemoryWrite(255,F("Serial Monitor not found."));
      break;
    }
  }
#else
  SerialMonitorActive=0;
#endif

  if (SerialMonitorActive)
  {
    vsMemoryWrite(255,F("Serial Monitor FOUND"));
    //vDelay(20000);
  }

  // This block is put here since the SD-card init happens before bluetooth/Virtuino init
  if (SDcard_Ready)
  {
    vsMemoryWrite(255,F("SD card ready."));
    if (SerialMonitorActive)
      Serial.println(F("SD-Card ready."));
  }
  else
  {
    vsMemoryWrite(255,F("missing SD card?"));
    if (SerialMonitorActive)
      Serial.println(F("\n *** SD-Card is NOT ready (missing SD card?). Use Phone-App to enable a re-try. *** \n"));
  }
  
  // READ CONFIG & CALIBRATION FILE FROM SD CARD (if one exists).
  // creation of the initial CONFIG & CALIBRATION FILE occurs when SAVE is pressed in the Virtuino Phone App.
  // the call below will read the current Config.txt file (if one exists).
  // it will overwrite our data in the Sensors[i] array: 
  // .Enabled, 
  // .OtherLabel
  // .Calib[j]
  Read_ConfigCalib();

  // Start the I2C interface (for the real time clock)
  Wire.begin();

  // set clock with an updated value
  // Setting the clock is done with a Blue Tooth command and the PhoneApp (so connecting a PC is not necessary).
  // these two functions can be used directly set the RTC; don't forget to re-comment them so the next Arduino reboot doesn't reset the date/time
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
  Serial.print(F("RTC Date Time: "));
  Serial.println(DateTimeString);
  Serial.print(F("RTC timestamp: "));
  Serial.println(rtc_timestamp);
#endif

  #ifdef USE_BLUETOOTH
    virtuinoRun();    // serial handler (this sends and receives our blue tooth data
  #endif
  VirtuinoSensorGroup=0;
  prev_VirtuinoSensorGroup=-1; // this will force loading of new sensor group as soon as virtuino starts
  //save the sensor group to virtuino
  viMemoryWrite(VIRTUINO_PIN_SYSTEM_ACTIVE_SENSOR_GROUP, VirtuinoSensorGroup);
  // need to set this so it writes without being manually told to
  /*
   * The code below is done in MySDcard_Setup()
  if (SDcard_Ready)
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_ENABLE_SDCARD_WRITING,1);
  else
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_ENABLE_SDCARD_WRITING,0);
   */
  //set all known Virtuino variables based on our configuration (that was hopefylly read-in above from the SD card)
  for(int i=0; i<32; i++)
  {
    viMemoryWrite((i+VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED),Sensors[i].Enabled);
    // 24 sensors are expected to be Hall sensors, 8 sensors need to have a type specified
    if ((i%8)>5) // this finds the two independent sensors (6&7) from each mux; must calculate the intended index values 0, 1, 2, 3, 4, 5, 6, 7
      viMemoryWrite( ( ((i/8)*2) + ((i%8)-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED ), Sensors[i].SensorType);
    vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_INTERNAL_NAME),Sensors[i].InternalLabel);
    vsMemoryWrite((i+VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED),Sensors[i].OtherLabel);
    // we do not send calibration settings unless we are on a CALIBRATION screen, and only for eight sensors at a time
    //for(int j=0; j<4; j++)
    //  vfMemoryWrite((?I?+VIRTUINO_PIN_OFFSET_CALIBRATION_POINTS),Sensors[i].Calib[j]); // 4 values x eight sensors at a time
    vfMemoryWrite((i+VIRTUINO_PIN_OFFSET_SENSOR_VALUES),Sensors[i].LastValue);
  } 
  
  // Create the header and rename / create new file 
  Create_Header();
  // Enable Power for any Sensor group that has at least one active sensor.
  EnableDisablePower_ForSensorGroups();
}
// *********************************************************************************************************************************************************
// LOOP
// *********************************************************************************************************************************************************
unsigned long EightBits=0;
unsigned long prev_EightBits=0;
int ConfigSaved=0;

void loop()
{
  LoopCnt++; // each time through, add one  used to calculate average time, min time, max time for loop logic

  // BLUETOOTH should always be enabled (unless we changed the system in some big ways)
  virtuinoRun();    // serial handler (this sends and receives our blue tooth data, and sets the VirtuinoActive flag

  // Get current milliseconds
  CurrentMillis = millis();
  if (CurrentMillis < PreviousMillis)
    flag_clock_rollover=1;

//TBD:  Calculate loop timing statistics: Min Loop time, Max Loop Time, average Loop time.
// Loop timing statistics are important to know to verify that the system can function as desired.
// If the max time is ever greater than one second, then we cannot store data at one second intervals.
  PreviousMillis = CurrentMillis; // may want to move this to the loop's end

  //check if Virtuino has been turned off, or no longer active/connected
  if ( VirtuinoActive && (CurrentMillis>(VirtuinoLastMillis+VIRTUINO_INACTIVITY_DELAY)) ) //VirtuinoLastMillis gets updated continuously when Virtuino is active
    VirtuinoActive=0; // Phone App has gone silent

  // perform software checks for Virtuino UI actions
  if (VirtuinoActive)
  {
    // if we are re-activating the SDcard, try initializing it.
    int tmp=viMemoryRead(VIRTUINO_PIN_SYSTEM_ENABLE_SDCARD_WRITING);
    if (tmp != prev_enable_SDcard)
    {
      SensorsSaveNext=0;
      if (tmp==1) // are we re-enabling the SDcard?  
      {
        MySDcard_Setup(); 
        prev_enable_SDcard=SDcard_Ready; // SD card may still not be ready 
        // if we are successful, then Create the header and rename / create new file 
        if (SDcard_Ready)
        {
          Create_Header();
        }
      }
      else // transition from enabled to disabled does not create any action
      {
        prev_enable_SDcard=tmp;
        vsMemoryWrite(255,F("SD card Disabled."));
        // set other LED icons to red.
        viMemoryWrite(VIRTUINO_PIN_SYSTEM_SD_STATUS, 0); //send to virtuino app... card not writing
        viMemoryWrite(VIRTUINO_PIN_SYSTEM_SDCONFIRM, 0); //send to virtuino app... card not writing
      }
    }

    // Look for change in "Active Group Sensor", and update Virtuino to reflect that sensor group
    VirtuinoSensorGroup=viMemoryRead(VIRTUINO_PIN_SYSTEM_ACTIVE_SENSOR_GROUP); // check which group is active
    if (VirtuinoSensorGroup != prev_VirtuinoSensorGroup)
    { //changing sensor group, load data into expected places
      #ifdef SHOW_DEBUG_TEXT
        Serial.print(F("Changed Sensor Group:"));
        Serial.print(prev_VirtuinoSensorGroup);
        Serial.print(F(" -> "));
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
            Serial.print(F("update virtuino on sensor type:"));
            Serial.print(i);
            Serial.print(F(" => "));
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

    // Any updates to the configuration must be transcribed from the currently active sensor group into the destination sensor's values
    // instead of blindly transfering everything all the time, we only do it after we receive a "setting" virtuino message
    // the VirtuinoSettingUpdate variable is set inside the Virtuino_code.h code when a "setting" command comes from Virtuino.
    // this code can be made more efficient by doing these updates at the point the message is received.
    if(VirtuinoSettingUpdate)
    {
      // Active sensor group indicates which sensors are being updated
      int dest_index = VirtuinoSensorGroup * 8;
      
      //info we need to transcribe:  (a) Sensor Enable/Disable  (b) sensor label/name   (c) calibration (d) sensor type
      for (int i=0;i<8;i++) // eight sensors for currently select mux group
      {
        //(a) Sensor Enable/Disable
        Sensors[dest_index+i].Enabled = viMemoryRead(i+VIRTUINO_PIN_OFFSET_ENABLE_DISABLE_SHARED); //read from virtuino app...
        // (b) sensor label/name 
        strncpy(Sensors[dest_index+i].OtherLabel, vsMemoryRead(i+VIRTUINO_PIN_OFFSET_ASSIGNED_NAME_SHARED).c_str(), 15); 
        Sensors[dest_index+i].OtherLabel[15]=0; // ensure we have a NULL terminator at end
        // (c) calibration - done below
        // (d) sensor type  24 sensors are expected to be Hall sensors, 8 sensors need to have a type specified (last two in each sensor group)
        if (i>=6) // only sensors 6 & 7 have this virtuino widget
        {
          // READ values from the PINs being used in the user interface (not the group).
          Sensors[dest_index+i].SensorType = viMemoryRead( (i-6) + VIRTUINO_PIN_OFFSET_NON_HALL_SENSOR_TYPES_SHARED);
          #ifdef SHOW_DEBUG_TEXT
            Serial.print(F("set sensor type:"));
            Serial.print(i);
            Serial.print(F(" <= "));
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
        for (int i=0;i<8;i++) // For the active (Virtuino) Mux group, search through all eight sensors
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
  } // end of if (VirtuinoActive)

  //Is it time to read the sensors?
  if ( (CurrentMillis > SensorsReadNext) || flag_clock_rollover)
  {
    SensorsReadNext = CurrentMillis + SENSORS_UPDATE_MSEC;

    // this code is used for debugging when we don't have our sensor system at hand
    #ifdef USE_RANDOM_SENSOR_VALUES
      for(int i=0;i<32;i++)
      {
        Sensors[i].LastValue += (1.0 * random(1, 40) / 100.0) -0.2;  // add  a random +/- 0.2 from the initial value
        if (Sensors[i].LastValue>5.0) 
          Sensors[i].LastValue=5.0;
        else if (Sensors[i].LastValue<0.0) 
          Sensors[i].LastValue=0.0;
      } 
      #ifdef BATTERY_VOLTAGE_ON_A8
        battery_voltage = analogRead(A8) * 5.0 / 1024.0;  // the battery voltage
      #endif
      #ifdef TEMPERATURE_ON_A9
        //LMT87 function returns a float of the temperature
        LMT87_temp = LMT87(analogRead(A9)); 
      #endif
    #endif
    
    // the code block below SHOULD be used when we are not using the above USE_RANDOM_SENSOR_VALUES
    #ifdef READ_SENSOR_VALUES
    // Read the actual Sensors
    // All the sensors are attached to MUXes, which need the MUX address to be set. 
    // The same address lines are shared by all the MUXes; instead of setting the address for each sensor, it is more efficient to set it for each address and read all the MUXes.
    for(int a=0;a<8;a++) // the address
    {
      MyMux_SetAddress(a);
      vDelay(2); //give the Muxes two milliseconds (after the address change) to stabalize the signal to the analog pins.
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
          val = analogRead(Sensors[sensor_index].analogPin);
          Sensors[sensor_index].LastValueInt = val;
          //Sensors[sensor_index].LastValue = (5.0 / 1024.0) * val; //our voltage
          Sensors[sensor_index].LastValue = val * 5.0 / 1024.0; //our voltage
// TBD: call code to get calibrated value
          vDelay(2);  // Arduino ADC needs a delay between successive reads... reading one ADC can impact another ADC
        }
      }
    }
      #ifdef BATTERY_VOLTAGE_ON_A8
        battery_voltage = analogRead(A8) * 5.0 / 1024.0;  // the battery voltage
        #ifdef SHOW_DEBUG_A8_A9
          Serial.print(F("Battery Voltage="));
          Serial.println(battery_voltage);
        #endif
      #endif
      #ifdef TEMPERATURE_ON_A9
        //LMT87 function returns a float of the temperature
        int lmt87 = analogRead(A9);
        LMT87_temp = LMT87(lmt87); 
        #ifdef SHOW_DEBUG_A8_A9
          Serial.print(F("  LMT87 voltage="));
          Serial.print((5.0*lmt87/1023));
          Serial.print(F("  BoxTemp="));
          Serial.println(LMT87_temp);
        #endif
      #endif
    #endif
    
    if ( SDcard_Ready==1 && ( VirtuinoActive==0 || (VirtuinoActive && (viMemoryRead(VIRTUINO_PIN_SYSTEM_ENABLE_SDCARD_WRITING)==1) ) ) )
    {
      if ( (CurrentMillis > SensorsSaveNext) || flag_clock_rollover)
      {
        SensorsSaveNext = CurrentMillis + (1000*viMemoryRead(VIRTUINO_PIN_SYSTEM_SENSOR_POLLING_SECONDS));
        //SAVE sensor Values to SD card
        Save_Data();
      }
    }

    //After Reading the Sensors, update the value sent to Virtuino
    // We can improve efficiency by only doing this IF the Virtuino App is active. If its not active/connected, then this is a waste of time.
    if (VirtuinoActive)
    {
      vfMemoryWrite(VIRTUINO_PIN_SYSTEM_BATTERY_VOLTAGE, battery_voltage);
      vfMemoryWrite(VIRTUINO_PIN_SYSTEM_BOX_TEMPERATURE, LMT87_temp);

      int src_index = VirtuinoSensorGroup * 8;
      for(int i=0;i<32;i++)
      {
        // when Virtuino sensor group is anything other than sensor group == 0, 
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
    ConfigSaved=0;
  }


  
  // check if the human user has told us to save our config & calibration via Virtuino App (only if it is active)
  if ( VirtuinoActive && viMemoryRead(VIRTUINO_PIN_SYSTEM_SAVE_COMMAND) && ConfigSaved==0)
  {
    // call the functions to save our config and calibration data to SD card
    Save_ConfigCalib();
    // once we have saved our data, reset the Virtuino App System screen
    VirtuinoChangesMade=0;
    PriorVirtuinoChangesMade=0;
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_ARDUINO_SAVING_REQUIRED , 0); // this will make the words "saved" appear next to the save button
    viMemoryWrite( VIRTUINO_PIN_SYSTEM_SAVE_COMMAND , 1); //this will make the save button change to Green
    ConfigSaved=1;
    Create_Header();
  }
 
  // get Clock's Date & Time (about once a second)
  if ((CurrentMillis > NextClockUpdate) || flag_clock_rollover)
  {  
    NextClockUpdate = CurrentMillis + CLOCK_UPDATE_MSEC;
    GetClockDateTime(); // this loads the RTC's clock value into our variables (year, month, day, hour, minute, second)
    rtc_datetime_unix = uUnixDate(fullYear, month, day, hour, minute, second);
    rtc_timestamp = rtc_datetime_unix.timestamp();

    if (VirtuinoActive) // only check if clock update is necessary when Virtuino App is active
    {
      VirtuinoTime = viMemoryRead(VIRTUINO_PIN_SYSTEM_SET_NEW_TIME); //read from virtuino app... if app changes this, then we know we need to update our real-time clock
      #ifdef DEBUG_CLOCK_RTC_PHONE
        Serial.print(F("Previous VirtuinoTime timestamp: "));
        Serial.println(PrevVirtuinoTime);
        Serial.print(F("         VirtuinoTime timestamp: "));
        Serial.println(VirtuinoTime);
      #endif
      if (PrevVirtuinoTime != VirtuinoTime)
      {
        PrevVirtuinoTime = VirtuinoTime;
        uUnixDate tmp_unix_date = uUnixDate(VirtuinoTime);
        // these two function calls directly set the RTC
        SetClockDate((tmp_unix_date.year()-2000), tmp_unix_date.month(), tmp_unix_date.day()); // two digit year, month, day
        SetClockTime(tmp_unix_date.hour(), tmp_unix_date.minute(), tmp_unix_date.second()); //hour, minute, second      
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
        Serial.println();
      #endif
      #ifdef DEBUG_CLOCK_RTC_PHONE
        Serial.print(F("RTC timestamp: "));
        Serial.println(rtc_timestamp);
        // Note: I could not get Virtuino to send the variable that was showing the real-time being continuously updated.
        // Hence the manual setting of a time, and then the button to send it to Arduino.
        uint32_t tmp_phone = viMemoryRead(VIRTUINO_PIN_SYSTEM_SET_NEW_TIME);
        uint32_t tmp_phone2 = viMemoryRead(VIRTUINO_PIN_SYSTEM_ARDUINO_RTC_VALUE); // this should be our rtc unix time
        Serial.print(F("Phone Clock: "));
        Serial.println(tmp_phone);
        Serial.print(F("SET Phone Clock: "));
        Serial.println(tmp_phone2);
      #endif
    }
  }

  // After the delay PWR_MGT_CHECK_STATUS_MSEC, re-enable Power to disabled groups (if not exceeding re-try attempts)
  // In Monitor for debugging: List All Power management groups flagging issues (if enabled via SHOW_PWR_MGT_ALERTS)
  if ((CurrentMillis > NextPwrMgtAlert) || flag_clock_rollover)
  {   
    NextPwrMgtAlert = CurrentMillis + PWR_MGT_CHECK_STATUS_MSEC;
    for(int i=0; i<8; i++)
    {
      if ( (PwrMgt[i].PwrMgt_Active == 1) && (PwrMgt[i].Deactivated == 1) && (PwrMgt[i].OverCurrentCount <=5) )
      {
        #ifdef SHOW_PWR_MGT_ALERTS
        Serial.print(F("Sensor Group "));
        Serial.print(i, DEC);
        Serial.print(F(" is "));
        if (PwrMgt[i].OverCurrentCount==5)
        {
          Serial.print(F(" PERMANENTLY"));
          PwrMgt[i].OverCurrentCount++;
        }
        Serial.print(F(" disabled.  It has triggered "));
        Serial.print(PwrMgt[i].OverCurrentCount, DEC);
        Serial.println(F(" times."));
        #endif
        
        if (PwrMgt[i].OverCurrentCount<5)
        {
          PwrMgt[i].Deactivated=0;
          digitalWrite(PwrMgt[i].EnablePin, HIGH);  // turn power back ON
          // reset sensor flag to show sensor as re-enabled 
          for (int s=PwrMgt[i].firstSensorIndex; s<=PwrMgt[i].lastSensorIndex; s++)
            Sensors[s].PwrDisabled = 0;
        }
        else
        {
          // Increment OverCurrentCount to 6 
          PwrMgt[i].OverCurrentCount++; // increment count of over current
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
        Serial.print(F(" Overcurrent on # "));
        Serial.println(i, DEC);
      }
    #endif
    if ( (PwrMgt[i].PwrMgt_Active == 1) && (PwrMgt[i].Deactivated == 0))
    {
      if ( digitalRead(PwrMgt[i].StatusPin) == LOW) 
      { // We have an overcurrent situation
        NextPwrMgtAlert = CurrentMillis + PWR_MGT_CHECK_STATUS_MSEC;
        // disable power to sensor group
        digitalWrite(PwrMgt[i].EnablePin, LOW);  // turn off power
        PwrMgt[i].OverCurrentCount++; // increment count of over current
        PwrMgt[i].Deactivated = 1; //tell code we have deactivated sensor group
        // flag sensors that have been disabled due to power management issue
        for (int s=PwrMgt[i].firstSensorIndex; s<=PwrMgt[i].lastSensorIndex; s++)
          Sensors[s].PwrDisabled = 1;
      }
    }
  }

  flag_clock_rollover=0;
} //end of loop()
