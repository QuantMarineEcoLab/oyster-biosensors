
/* This code has been modified from the original code (save this file to a new name before grabbing a new version for the original auther).
 *  
 * Virtuino Bluetooth example 2 without library (Completed code)
 * All the necessary code is included in this sketch
 * Supported boards: UNO, NANO, MINI and any other board with Serial connection
 * Example name = "Bluetooth example for Serial port connection with the bluetooth module"
 * Created by Ilias Lamprou
 * Updated Jun 09 2019
 * This is the minimum code
 * Download latest Virtuino android app from the link: https://play.google.com/store/apps/details?id=com.virtuino_automations.virtuino
 * 
 * !!! READ THIS !!!!
 * (1) The Virtuino (phone) app sends/receives all data as text strings
 * (2) The "V" pins are the only variables that have some flexibility... all the other types are hard-coded/constrained inside the phone app.
 * (3) A "V" pin can be any data type... however, the Arduino App must know what type each pin is in order to convert/consume it.
 * (4) There are be upto 255 "V" pins. Pre-allocate blocks to certain data-types.
 *     For example,  V_FLOAT_PIN_START   0   V_FLOAT_PIN_END  63 
                     V_STRING_PIN_START 64  V_STRING_PIN_END 127 
                     V_INT_PIN_START   128  V_INT_PIN_END    255  
 *     In the code below, the memory block size is 32 (V_BLOCK_SIZE_MEMORY).  Keeping this block size the same for all datatypes keeps the code simple!
 * (5) Modify the code in the functions below to convert the data being sent/received as those data types for pins in those ranges.
 * (6) The Virtuino (phone) app only sends/requests data for variables it is using. It does not send/request all 255 "v" pins.
 * (7) The virtuinoRun() DOES NOT need to be called every loop cycle when the phone app is off!!!!
 *     Instead, you could add logic to only call virtuinoRun() that frequently when the BlueTooth Virtuino app is actively running.
 *     Otherwise, call it every five seconds so we can detect that it is running.
 *     
 *     HOWEVER, the cost of calling it every loop cycle is: one function call and one check if Serial3 has received a character from the Virtuino app.
 *     Since those two things are very low cost... Don't worry about it.
 * (8) The original code used hardware Serial1 ... that code was changed to use hardware Serial3
 */

// ATTENTION...
// Replace the Serial# with the Serial port you are using!
// the initial library used "Serial1" : The Oyster Observers project is using "Serial3"

// Code to use Serial port
// connect the arduino RX pin 0 to bluetooth module TX pin   
//connect the arduino TX pin 1 to bluetooth module RX pin.  
// YOU MAY NEED A VOLTAGE DIVIDER between the Aruino Tx and the Bluetooth Rx!!! MOST BlueTooth boards use 3.3 logic

// the define below will print everything being received/sent from/to Virtuino App
// it is a bit of a firehose on full power
//#define DEBUG_VIRTUINO_VERBOSE
// show virtuino REQUEST commands
//#define DEBUG_VIRTUINO_VERBOSE_R
// show virtuino SET commands
//#define DEBUG_VIRTUINO_VERBOSE_S
// show virtuino commands related to the date/time
//#define DEBUG_VIRTUINO_VERBOSE_DATE


String inputBuffer = "";        // a String to store the incoming data
unsigned long VirtuinoChangesMade=0;
unsigned long VirtuinoActive=0;
unsigned long VirtuinoLastMillis;

uint8_t VirtuinoCalibrationFlags[32]; 
unsigned long VirtuinoCalibration=0;
unsigned long VirtuinoSettingUpdate=0; // this is set (to 1) whenever Virtuino sends an update change

// Note Virtuino pins are pre-assigned a datatype: 0..63:float    64..127:string    128..255:integer
// the type conversion from the Bluetooth string is done within the Virtuino code.
// use vfMemoryWrite() vfMemoryRead() for floats
#define V_FLOAT_MEMORY_SIZE 64
#define V_FLOAT_PIN_START 0
#define V_FLOAT_PIN_END 63
#define V_FLOAT2_MEMORY_SIZE 10
#define V_FLOAT2_PIN_START 240
#define V_FLOAT2_PIN_END 249
// use vsMemoryWrite() vsMemoryRead() for strings
#define V_STRING_MEMORY_SIZE 64
#define V_STRING_PIN_START 64
#define V_STRING_PIN_END 127
#define V_STRING2_MEMORY_SIZE 6
#define V_STRING2_PIN_START 250
#define V_STRING2_PIN_END 255
// use viMemoryWrite() viMemoryRead() for integers
#define V_INT_MEMORY_SIZE 112
#define V_INT_PIN_START 128
#define V_INT_PIN_END 239
// Virtuino V memory size (default is 32).  This is used by other data types. (like digital pins)
// You can increase it to 255 (divided by the # of datatypes) or to decrease it in case you want to reduce the memory
#define V_BLOCK_SIZE_MEMORY 32
//This array will synchronized with Virtuino V memory
float Vf_memory[V_FLOAT_MEMORY_SIZE];   // an array of floats for pins 0->63
float Vf2_memory[V_FLOAT2_MEMORY_SIZE];   // an array of floats for pins 0->63
String Vs_memory[V_STRING_MEMORY_SIZE]; // an array of strings for pins 64->127
String Vs2_memory[V_STRING2_MEMORY_SIZE]; // an array of strings for pins 250->255
uint32_t Vi_memory[V_INT_MEMORY_SIZE]; // an array of integers for pins 128->255

// Virtuino DV memory size (default is 32). You can increase it to 99 or to decrease it in case you want to reduce the memory
// Running low on memory... disabling this Virtuino data type (since we are not using it)
//int DV_memory[V_BLOCK_SIZE_MEMORY];   // create an array to store the DV memory variables. This array will synchronized with Virtuino DV memory

// TEXT DATA TYPES HAVE BEEN OBSOLETED IN VIRTUINO 6 PHONE APP!
#define textVariablesCount 2    // only two text variables are enabled in this code
// Running low on memory... disabling this Virtuino data type (since we are not using it)
//String textVariable[textVariablesCount];   // array with variables for storing the incoming from Virtuino text.

unsigned long t=0;

int oldState=-1;
int pwm_value=0;      // temp variable
//=================================================== setup
//===================================================
/*
void setup() {
  // initialize serial:
  Serial3.begin(9600);
  
  inputBuffer.reserve(200); // reserve 200 bytes for the inputBuffer:
  pinMode(13,OUTPUT);       // On Virtuino panel add a switch to control this pin
  pinMode(6,INPUT);         // Connect a switch to this pin
  vfMemoryWrite(5,23.45);    // Example: how to write an initial value to V memory 5. On Virtuino add a value display to V5 to read this value
  dvMemoryWrite(3,12);      // Example: how to write an initial value to DV memory 3. On Virtuino add a value display to DV3 to read this value
}
*/
//=================================================== setup
//===================================================

/*
void loop() {
  virtuinoRun();    // serial handler

  //-- example on how to send sensor values every 3 seconds to Virtuino
  if (millis()-t>3000) {    // every 3 seconds send the sensors' values to the Virtuino app
      vfMemoryWrite(5,random(100));     // replace with your sensor variable. Write the sensor value to V memory 0
      dvMemoryWrite(3,random(100));    // replace with your sensor variable. Write the sensor value to DV memory 0
      t=millis();
  }

  //-- example on how to read a variable from Virtuino
  if (oldState!=vMemoryRead(6)) {   // check if the state of the V6 has changed
    if (vMemoryRead(6)==1){ 
     // do something  
    }
    else {}// do something else 
    oldState=vMemoryRead(6);   // store the last state
  }

  vDelay(1000);    // use this vDelay instead of the default delay()
}
*/


//=================================================== sendCommand
/* Call this void every time you want to send data to Virtuino app
 * Avoid to call this void on every cycle of void loop. 
 * Type can be a char like V, D, Q, A, O
 * V = V memory (float)
 * D = DV memory (int)
 * Q = Input or output state (0 or 1)
 * O = Analog output value (0-255)
 */
void sendCommand(char type, int pin, String data){
  Serial3.print('!');
  Serial3.print(type);
  if (pin<10) Serial3.print('0');
  Serial3.print(String(pin));
  Serial3.print('=');
  Serial3.print(data);
  Serial3.print('$');
  #ifdef DEBUG_VIRTUINO_VERBOSE
    Serial.print("  RESPONSE: ");
    Serial.print('!');
    Serial.print(type);
    if (pin<10) Serial.print('0');
    Serial.print(String(pin));
    Serial.print('=');
    Serial.print(data);
    Serial.println('$');
  #endif
}

//=================================================== onConnected
//===================================================
//This void is called every time the Virtuino app is connected with the bluetooth module
void onConnected(){
  sendCommand('M',0, F("Hello Oyster Observers"));     // Send a message to the Virtuino app
                                            // The app will show the text as Toast message
  //sendCommand('V',2, 128);                // You can send from here some variables as starting values
}


//=================================================== onCommandReceived
//===================================================
/*This void is called every time the Virtuino app wants to write values to variables or to enable/disable
 */
// V_FLOAT_PIN_START   0   V_FLOAT_PIN_END  63 
// V_STRING_PIN_START 64  V_STRING_PIN_END 127 
// V_INT_PIN_START   128  V_INT_PIN_END    250 
// V_STRING2_PIN_START 251  V_STRING2_PIN_END 255
void onCommandReceived(char type, int pin, String data){
  switch (type){
    case 'V' :     // type: V memory  
        VirtuinoSettingUpdate=true; // this flags the fact that some data was set by the config screen... the arduino program must map that into the correct sensor.
         if ((pin>=V_FLOAT_PIN_START) & (pin<=V_FLOAT_PIN_END)) Vf_memory[(pin-V_FLOAT_PIN_START)]=data.toFloat();  
         if ((pin>=V_FLOAT2_PIN_START) & (pin<=V_FLOAT2_PIN_END)) Vf2_memory[(pin-V_FLOAT2_PIN_START)]=data.toFloat();  
         if ((pin>=V_INT_PIN_START) & (pin<=V_INT_PIN_END))
         {
            Vi_memory[(pin-V_INT_PIN_START)]=data.toInt();
            if ((pin>=160) & (pin<=167)) //V160..V167 : integer value that triggers calibration setting of a specific sensor 0..7 (the only ones encoded in the Virtuino App)
            {
              VirtuinoCalibrationFlags[pin-160]=data.toInt(); // initial values were 0,5,10,15 ... someone could have changed the values
              VirtuinoCalibration=true;
            }
         }
         if ( (pin>=V_STRING_PIN_START) & (pin<=V_STRING_PIN_END) ) 
         {
            String s=data;
            s.replace("%21","!"); // the text charactes ! and $ are encoded on the received text
            s.replace("%24","$");
            Vs_memory[(pin-V_STRING_PIN_START)]=s;
         }
         else if ( (pin>=V_STRING2_PIN_START) & (pin<=V_STRING2_PIN_END) )
         {
            String s=data;
            s.replace("%21","!"); // the text charactes ! and $ are encoded on the received text
            s.replace("%24","$");
            Vs2_memory[(pin-V_STRING2_PIN_START)]=s;
         }
    break;
/*
 * // Running low on memory... disabling this Virtuino data type (since we are not using it)    
    case 'D' :    // type: DV memory 
         if ((pin>=0) & (pin<V_BLOCK_SIZE_MEMORY)) DV_memory[pin]=data.toInt();   // DV0
    break;
 */
    case 'Q' :    // type: digital IO 
        if (data.toInt()==1) digitalWrite(pin,HIGH); 
        else digitalWrite(pin,LOW);
    break;
    case 'O' :    // type: PWM
        analogWrite(pin,data.toInt());
    break;
/*    
 * // Running low on memory... disabling this Virtuino data type (since we are not using it)    
   case 'T' :    // type: Text //OBSOLETE!!! Virtuino will never send
       if ((pin>=0) || (pin<textVariablesCount)) { 
         String s=data;
         s.replace("%21","!"); // the text charactes ! and $ are encoded on the received text
         s.replace("%24","$");
         textVariable[pin]=s;     
       }
    break;
  */
   case 'C' : onConnected();
                data="Hello Oyster Observers!";   // Send a firmware code to the Virtuino app
      break;
  }
  //commenting out the line below REALLY helps with performance!
  //sendCommand(type,pin,data);    // If the 'confirmation' option on the server settings is enabled, the code has to send a reply with the same command 
}

//=================================================== onCommandReceivedForInfo
//===================================================
/*This void is called every time the Virtuino app wants to read the state of the digital IOs,
  variables, sensors, analog inputs, PWM pins
  You have to send a replay with the correct value or nothing
  V = V memory (float)
  D = DV memory (int) (meant to be a digital pin)
  Q = Input or output state (0 or 1)
  A = Analog input value 
  O = Analog output value 
  T = text value
  C = on connected state
  */
// V_FLOAT_PIN_START   0   V_FLOAT_PIN_END  63 
// V_STRING_PIN_START 64  V_STRING_PIN_END 127 
// V_INT_PIN_START   128  V_INT_PIN_END    255  
void onCommandReceivedForInfo(char type, int pin){
  switch (type){
    case 'V' :     // type: V memory 
        if ((pin>=V_FLOAT_PIN_START) & (pin<=V_FLOAT_PIN_END)) sendCommand('V',pin,String(Vf_memory[(pin-V_FLOAT_PIN_START)]));   
        if ((pin>=V_FLOAT2_PIN_START) & (pin<=V_FLOAT2_PIN_END)) sendCommand('V',pin,String(Vf2_memory[(pin-V_FLOAT2_PIN_START)]));   
        if ((pin>=V_INT_PIN_START) & (pin<=V_INT_PIN_END)) sendCommand('V',pin,String(Vi_memory[(pin-V_INT_PIN_START)])); 
        if ((pin>=V_STRING_PIN_START) & (pin<=V_STRING_PIN_END)) {  
            String s = Vs_memory[(pin-V_STRING_PIN_START)];
            s.replace("!","%21"); // in case the textVariable contains the charactes ! or $ you have to encode them before the sending
            s.replace("$","%24");
            sendCommand('V',pin,s); 
         }
        else if ((pin>=V_STRING2_PIN_START) & (pin<=V_STRING2_PIN_END)) {  
            String s = Vs2_memory[(pin-V_STRING2_PIN_START)];
            s.replace("!","%21"); // in case the textVariable contains the charactes ! or $ you have to encode them before the sending
            s.replace("$","%24");
            sendCommand('V',pin,s); 
         }    break;
/*         
 * // Running low on memory... disabling this Virtuino data type (since we are not using it)
    case 'D' :    // type: D memory 
         if ((pin>=0) & (pin<V_BLOCK_SIZE_MEMORY)) sendCommand('D',pin, String(DV_memory[pin]));   // V1
    break;
 */
    case 'A' :    // type: A analog input
        if (pin==0) sendCommand('A',pin, String (analogRead(A0)));   // A0
        else if (pin==1) sendCommand(type,pin,String(analogRead(A1)));   // A1
        else if (pin==2) sendCommand(type,pin,String(analogRead(A2)));   // A2
        // else if (pin==3) ...  
    break;
    case 'Q' :    // type: digital IO 
        sendCommand('Q',pin, String (digitalRead(pin)));   // return the state of a digital pin
    break;
   case 'O' :    // type: PWM
          pwm_value = pulseIn(pin, HIGH);  // return the value of a pwm pin.  Avoid to use this code for PWM. Prefer to store the PWM value to a variable. 
          pwm_value = pwm_value /7.85;
          if ((pwm_value==0) & (digitalRead(pin)==HIGH)) pwm_value=255;
          sendCommand('O',pin, String (pwm_value));   // return the state of a PWM
    break;
 /*
  * // Running low on memory... disabling this Virtuino data type (since we are not using it)
   case 'T' :  //THIS IS OBSOLETE, VIRTUINO WILL IGNORE
        if ((pin>=0) || (pin<textVariablesCount)) { 
        String s=textVariable[pin];
        s.replace("!","%21"); // in case the textVariable contains the charactes ! or $ you have to encode them before the sending
        s.replace("$","%24");
        sendCommand('T',pin,s);      
        } 
    break;
  */
  }
 }

//=================================================== virtuinoRun
/*
  SerialEvent occurs whenever a new data comes in the hardware serial RX. 
  (ORINICAL COMMENT) This routine is run on every cycle of void loop, so using delay inside loop can delay response. 
  (Current behavior) when bluetooth is deemed active, we call this every cycle of void loop.  Otherwise we occassionaly check it to see if bluetooth is active.

  Virtuino messages start with '!' and end with '$'.  The input buffer is cleared with '!', and the arduino action occurs with '$'; inbetween we read the incoming characters.
  The hardware serial receive buffer on the Arduino Mega is 64 bytes in size. The hardware buffer is 1 byte per direction of data transfer, and the Serial library transfers this byte in an extra buffer (64 bytes big) from an ISR. 
*/
void virtuinoRun(){
  while (Serial3.available())
  {
    char inChar = (char)Serial3.read();
    if (inChar=='!') inputBuffer = ""; // "!" means start of new message... clear buffer to receive a single clean message
    else if (inChar=='$') 
    { // "$" means end of message.  Process the message
      char type=inputBuffer.charAt(0);
      if (inputBuffer.charAt(3)=='=') 
      {
        VirtuinoActive=1;
        VirtuinoLastMillis=millis();
        int pin = inputBuffer.substring(1,3).toInt(); //two-digit number received
        if (inputBuffer.charAt(4)=='?')
        {
          #ifdef DEBUG_VIRTUINO_VERBOSE_R
            Serial.print("REQUESTED: ");
            Serial.println(inputBuffer);
          #endif      
          onCommandReceivedForInfo(type,pin);
        }
        else
        {
          #ifdef DEBUG_VIRTUINO_VERBOSE_S
            Serial.print(">> SETTING <<: ");
            Serial.println(inputBuffer);
          #endif      
          onCommandReceived(type,pin,inputBuffer.substring(4));
          VirtuinoChangesMade=1;
        }
      }
      else if (inputBuffer.charAt(4)=='=') // missing second check which occurs with three digit numbers
      {
        VirtuinoActive=1;
        VirtuinoLastMillis=millis();
        int pin = inputBuffer.substring(1,4).toInt();
        if (inputBuffer.charAt(5)=='?')
        {
          #ifdef DEBUG_VIRTUINO_VERBOSE_R
            Serial.print("REQUESTED: ");
            Serial.println(inputBuffer);
          #endif      
          onCommandReceivedForInfo(type,pin);
        }
        else
        {
          #ifdef DEBUG_VIRTUINO_VERBOSE_S
            Serial.print(">> SETTING <<: ");
            Serial.println(inputBuffer);
          #endif      
          onCommandReceived(type,pin,inputBuffer.substring(5));
          VirtuinoChangesMade=1;
        }
      }
      else // IGNORING
      {
          Serial.print(F("*** UNRECOGNIZED VIRTUINO MESSAGE ***: "));
          Serial.println(inputBuffer);
      }
      inputBuffer = "";
      break;
    }
    else inputBuffer += inChar;
  }
}
//====================================================== 
/* Use this void instead of the default Delay 
 * This void doesn't block the communication 
 */
void vDelay(unsigned int milliseconds=100){
   unsigned long m=millis();
   while (millis()-m<milliseconds) virtuinoRun();
}

//===================================================== V_FLOAT_PIN_START 0      V_FLOAT_PIN_END 63  
void vfMemoryWrite(int pin,float value){
  if ((pin>=V_FLOAT_PIN_START) & (pin<=V_FLOAT_PIN_END)) Vf_memory[(pin-V_FLOAT_PIN_START)]=value; 
  if ((pin>=V_FLOAT2_PIN_START) & (pin<=V_FLOAT2_PIN_END)) Vf2_memory[(pin-V_FLOAT2_PIN_START)]=value; 
}
//=====================================================
float vfMemoryRead(int pin){
  if ((pin>=V_FLOAT_PIN_START) & (pin<=V_FLOAT_PIN_END)) return Vf_memory[(pin-V_FLOAT_PIN_START)]; 
  else if ((pin>=V_FLOAT2_PIN_START) & (pin<=V_FLOAT2_PIN_END)) return Vf2_memory[(pin-V_FLOAT2_PIN_START)]; 
  else return 0;
}
//===================================================== V_INT_PIN_START 128 V_INT_PIN_END 255  
void viMemoryWrite(int pin,uint32_t value){
  if ((pin>=V_INT_PIN_START) & (pin<=V_INT_PIN_END)) Vi_memory[(pin-V_INT_PIN_START)]=value;  
}
//=====================================================
uint32_t viMemoryRead(int pin){
  if ((pin>=V_INT_PIN_START) & (pin<=V_INT_PIN_END)) return Vi_memory[(pin-V_INT_PIN_START)]; 
  else return -1;
}
//=====================================================
void vsMemoryWrite(int pin,String value){
  if ((pin>=V_STRING_PIN_START) & (pin<=V_STRING_PIN_END))  Vs_memory[(pin-V_STRING_PIN_START)]=value;  
  else if ((pin>=V_STRING2_PIN_START) & (pin<=V_STRING2_PIN_END))  Vs2_memory[(pin-V_STRING2_PIN_START)]=value;  
}
//=====================================================  V_STRING_PIN_START 64  V_STRING_PIN_END 127 
String vsMemoryRead(int pin){
  if ((pin>=V_STRING_PIN_START) & (pin<=V_STRING_PIN_END)) return Vs_memory[(pin-V_STRING_PIN_START)]; 
  else if ((pin>=V_STRING2_PIN_START) & (pin<=V_STRING2_PIN_END)) return Vs2_memory[(pin-V_STRING2_PIN_START)]; 
  else return "";
}
/*
 * Running low on memory... disabling this Virtuino data type (since we are not using it)
//=====================================================
void dvMemoryWrite(int pin,int value){
  if ((pin>=0) & (pin<V_BLOCK_SIZE_MEMORY)) DV_memory[pin]=value; 
}
//=====================================================
float dvMemoryRead(int pin){
  if ((pin>=0) & (pin<V_BLOCK_SIZE_MEMORY)) return DV_memory[pin]; 
  else return 0;
}
*/
// V_FLOAT_PIN_START   0   V_FLOAT_PIN_END  63 
// V_STRING_PIN_START 64  V_STRING_PIN_END 127 
// V_INT_PIN_START   128  V_INT_PIN_END    255  
