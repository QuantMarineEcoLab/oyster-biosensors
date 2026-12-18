/*
 * Inpiration came from: https://forum.arduino.cc/t/bluetooth-hc-06-configuration/417873/3
 * 
 * This file's one-and-only function updates a HC-06 BlueTooth module's name, password, and baud-rate.
 * It prints status information to the Serial Monitor.
 * It can be called repeatedly, but that is an in-efficient thing to do... 
 * Once it has been run, the HC-06 will retain that configuration.
 * 
 * In order for this to work, the RED LED on the module must be blinking (indicating the module has not connected to anything).
 * Also, it is assumed you have wired the Rx and Tx lines correctly (with a voltage divider if necessary).
 * 
 * The baudrate parameters supported are: 1=1200, 2=2400, 3=4800, 4=9600, 5=19200, 6=38400, 7=57600, 8=115200
 * How fast you can go depends on numerous factors, two of which are:
 *  (1) Speed of your processor and your boards native capabilities
 *  (2) Circuit Quality: capcitance, voltage divider impacts, and length of your wiring; these impact the signal quality.
 *      If the circuit quality is low, you'll need to run at a lower speed (like the default 9600).
 *      If you try faster speeds and experience inconsistant behavior, lower the speed.
 *  NOTE 1: It is possible to make your board non-functional by increasing the speed to a level the cannot be re-achieved.
 *  This code uses hardware Serial3.  You will need to modify this code to match your Bluetooth serial connection (when used elsewhere).
 */

//The following must be commented out in order for the actual program to run; 
//if enabled it will re-config the HC-06 and then sit in a forever loop. See BlueTooth_HC06_Config.h for more info.
// REMEMBER: THE HC-06 MUST NOT BE CONNECTED !!!!!
//#define BLUETOOTH_RECONFIG_MODULE

#ifdef BLUETOOTH_RECONFIG_MODULE
void BlueToothReConfig(String myName, String myPin, int BaudRate)
{
  int use_CRLF_send = 0; //some HC-06 devices (from same supplier) do not want the CRLF
  int use_CRLF_rec = 0; //some HC-06 devices (from same supplier) do not want the CRLF
  String response = ""; // response from HC-06 
  response.reserve(50);
  String command = ""; // command to HC-06 
  command.reserve(50);
  String tmp;
  String BaudRates[]={"x","1200","2400","4800","9600","19200","38400","57600","115200"};
  int br;
  int CurrentBaudRate=0;

  // do some parameter checking
  if (BaudRate<1 || BaudRate>8)
  {
    Serial.println("BT: INVALID baudrate parameter");  
    return;
  }
  myName.trim();
  if (myName.length()<4) 
  {
    Serial.println("BT: trimmed Name must be longer than four characters");  
    return;
  }
  tmp = myPin;
  tmp.trim();
  if (myPin.length()!=4 || tmp.length()!=4 || myPin.toInt()<0 || myPin.toInt()>9999 ) 
  {
    Serial.println("BT: INVALID PIN parameter");  
    return;
  }
  for (int i=0; i<4; i++)
  {
    if (!isDigit(myPin[i]))
    {
      Serial.println("BT:  four digit PIN must be numeric");  
      return;
    }
  }
  
  Serial.println("BT: finding the current baudrate");  
// 1: find the current baudrate
  for (br=1; br<9;br++)
  {
    Serial.print("BT: checking ");  
    Serial.print(BaudRates[br]);  
    Serial.println(" baud by sending a PING.");  
    
    Serial3.begin(BaudRates[br].toInt());
    if (use_CRLF_send)
      Serial3.println("AT");   //PING
    else
      Serial3.print("AT");   //PING
    delay(1000); // give the module half a sec to respond
    response = "";
    if (Serial3.available())
    {
      while(Serial3.available()) 
      { // While there is more to be read, keep reading.
        delay(15);
        char c = Serial3.read();
          response += c;    
      }
    }
    Serial.println(response);
    // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
    if ((response == "OK\r\n") || (response == "OK"))
    {
      Serial.println("OK acknowledged");
      CurrentBaudRate=br;
      break; // exit for loop with br value
    }
    response=""; // reset to an empty string
  }
  if (CurrentBaudRate==0)
  {
    Serial.println("BT: Baudrate NOT found.  Quitting!");
    return;
  }
  Serial.print("BT: Current BuadRate is: ");  
  Serial.println(BaudRates[CurrentBaudRate]);  

  // send a PING
  response="";
  Serial.println("BT: Sending PING to clear queue.");  
  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(1500); // give the module half a sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);

// Read Name and Pin
// HC-06 does not provide a means of seeing either.
 
// 2: Set New name
  response=""; // reset to an empty string
  Serial.print("BT: Setting NEW name to '");  
  Serial.print(myName);  
  Serial.println("'");  
  command = "AT+NAME" + myName;
  if (use_CRLF_send)
    Serial3.println(command);   //new name
  else
    Serial3.print(command);   //new name
  delay(1500); // give the module sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);
  // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
  // NOTE 2: on my module, I do not get a response (even waiting 10 seconds).
  if ((response != "OKname\r\n") && (response != "OKsetname") && (response != "OKsetname\r\n"))
    Serial.println("Name change may have FAILED!?");

  // send a PING
  response="";
  Serial.println("BT: Sending a PING to clear queue.");  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(1500); // give the module half a sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);
  
// 3: Set New Pin
  response=""; // reset to an empty string
  Serial.print("BT: Setting NEW Pin to '");  
  Serial.print(myPin);  
  Serial.println("'");  
  command = "AT+PIN" + myPin;
  if (use_CRLF_send)
    Serial3.println(command);   //new pin
  else
    Serial3.print(command);  //new pin

  delay(1500); // give the module a sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);
  // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
  if ((response != "OKSetPin\r\n") && (response != "OKsetPIN"))
    Serial.println("PIN change FAILED!");
  else
    Serial.println("PIN change SUCCESSFUL.");

// send an AT PING
  response="";
  Serial.println("BT: Sending a PING to clear queue.");  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(1500); // give the module half a sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);

  
// 4: Update BaudRate
  response=""; // reset to an empty string
  char c='0'+BaudRate;
  Serial.print("BT: Setting BuadRate to: ");  
  Serial.println(BaudRates[BaudRate]);  
  command = "AT+BAUD";
  command += c;
  Serial.print("BT: Using command: ");  
  Serial.println(command);  

  // Set new baud rate with Serial Hardware... 
  if (use_CRLF_send)
    Serial3.println(command);   //new baud rate
  else
    Serial3.print(command);   //new baud rate

  // HOW DO we get a response??? at what rate is OK sent?
  // my research indicates the baud rate will change instantly, and the OK will be sent at the new baud rate.
  // The ABOVE was NOT true.  The OK##### is sent at old rate.
  //Serial3.begin(BaudRates[BaudRate].toInt());

  // Some sources recommend resetting the module after a baud rate change using AT+RESET
  //if (use_CRLF_send)
  //  Serial3.println("AT+RESET");   //new baud rate
  //else
  //  Serial3.print("AT+RESET");   //new baud rate
  
  delay(1000); // give HC-06 module 500msec to respond
  response=""; // reset to an empty string
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(25);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);
  //Serial3.begin(BaudRates[BaudRate].toInt());
  // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
  //if ((response != "OK\r\n") && (response != "OK"))
  //if (strncmp((const char *) response, "OK", 2) != 0)
  if ((response[0] != 'O') || (response[1] != 'K'))
    Serial.println("Buad rate change likely Failed?");
  else
    Serial.println("Received OK... we should be good.");

  delay(1500); // give the module half a sec to respond

  // Some sources recommend resetting the module after a baud rate change using AT+RESET
  if (use_CRLF_send)
    Serial3.println("AT+RESET");   //new baud rate
  else
    Serial3.print("AT+RESET");   //new baud rate



  Serial.print("\nSetting baud rate to:");
  Serial.println(BaudRates[BaudRate].toInt());
  Serial3.begin(BaudRates[BaudRate].toInt());

  delay(1500); // give the module half a sec to respond

  // Some sources recommend resetting the module after a baud rate change using AT+RESET
  if (use_CRLF_send)
    Serial3.println("AT+RESET");   //new baud rate
  else
    Serial3.print("AT+RESET");   //new baud rate

  delay(1500); // give the module half a sec to respond
  
  // sending a "AT" PING at new BAUD RATE
  response="";
  Serial.println("BT: Sending an 'AT' PING at new BAUD RATE to test.");  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(500); // give the module half a sec to respond
  if (Serial3.available())
  {
    while(Serial3.available()) 
    { // While there is more to be read, keep reading.
      delay(5);
      char c = Serial3.read();
        response += c;    
    }
  }
  Serial.println(response);
}
#endif
