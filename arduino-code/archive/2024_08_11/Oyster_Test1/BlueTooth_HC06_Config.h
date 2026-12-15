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
 * How fast you can go depends on these factors:
 *  (1) Speed of your processor and your boards native capabilities
 *  (2) Circuit Quality: capcitance, voltage divider impacts, and length of your wiring; these impact the signal quality.
 *      If the circuit quality is low, you'll need to run at a lower speed (like the default 9600).
 *      If you try faster speeds and experience inconsistant behavior, lower the speed.
 *  NOTE 1: It is possible to make your board non-functional by increasing the speed to a level the cannot be re-achieved.
 *  Note 2: The "internet" indicates that, for Arduinos, 38400 is toward the end of reliability (likely an out of date sentiment)
 *  We have found 57600 to work well.
 *  This function uses hardware Serial3.  You will need to modify this code to match your Bluetooth serial connection.
 */
void BlueToothReConfig(String myName, String myPin, int BaudRate)
{
  int use_CRLF_send = 0; //some HC-06 devices (from same supplier) do not want the CRLF
  int use_CRLF_rec = 0; //some HC-06 devices (from same supplier) do not want the CRLF
  String response = ""; // response from HC-06 
  response.reserve(200);
  String command = ""; // command to HC-06 
  command.reserve(200);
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
    Serial.print("BT: trying ");  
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
  delay(1000); // give the module half a sec to respond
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
  delay(1000); // give the module sec to respond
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
  // NOTE 2: on my module, I do not get a response (even waiting 10 seconds).
  if ((response != "OKname\r\n") && (response != "OKsetname"))
    Serial.println("Name change may have FAILED!?");

  // send a PING
  response="";
  Serial.println("BT: Sending a PING to clear queue.");  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(1000); // give the module half a sec to respond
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

  delay(1000); // give the module a sec to respond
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
  // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
  if ((response != "OKSetPin\r\n") && (response != "OKsetPIN"))
    Serial.println("PIN change FAILED!");

  // send a PING
  response="";
  Serial.println("BT: Sending a PING to clear queue.");  
  if (use_CRLF_send)
    Serial3.println("AT");   //PING
  else
    Serial3.print("AT");   //PING
  delay(1000); // give the module half a sec to respond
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

  
  // Update BaudRate
  response=""; // reset to an empty string
  char c='0'+BaudRate;
  Serial.print("BT: Updating BuadRate to: ");  
  Serial.println(BaudRates[BaudRate]);  
  command = "AT+BAUD";
  command += c;
  Serial.print("BT: Using command: ");  
  Serial.println(command);  

  // Set new baud rate with Serial Hardware... 
  //if (use_CRLF_send)
    Serial3.println("command");   //new baud rate
 // else
 //   Serial3.print("command");   //new baud rate

  // HOW DO we get a response??? at what rate is OK sent?
  Serial3.begin(BaudRates[BaudRate].toInt());
  
  delay(500); // give HC-06 module 500msec to respond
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
  Serial3.begin(BaudRates[BaudRate].toInt());
  // NOTE: Not all BlueTooth modules will add the carriage-return line-feed characters to the response.
  if ((response != "OK\r\n") && (response != "OK"))
    Serial.println("Was buad rate change succesfull?");

  // send a PING
  response="";
  Serial.println("BT: Sending a PING to clear queue.");  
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
