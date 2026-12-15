DS3231 myRTC;
bool century = false;
bool h12Flag;
bool pmFlag;
byte alarmDay, alarmHour, alarmMinute, alarmSecond, alarmBits;
bool alarmDy, alarmH12Flag, alarmPmFlag;
byte year;
int fullYear;
byte month;
byte day;
byte dOW;
byte hour;
byte minute;
byte second;
byte temperature;
String DateTimeStr;

char const * wdays[] = {"Sat", "Sun", "Mon", "Tue", "Wed", "Thu", "Fri"};

// this function retrieves the date time into the above (global) variables
void GetClockDateTime()
{
  myRTC.setClockMode(false);  // set to 24h
  year = myRTC.getYear();
  fullYear = year+2000;
  month = myRTC.getMonth(century);
  day = myRTC.getDate();
  dOW = myRTC.getDoW();
  
  hour = myRTC.getHour(h12Flag, pmFlag);
  minute = myRTC.getMinute();
  second = myRTC.getSecond();
  temperature = myRTC.getTemperature();
}

// this function SETs the date from passed in variables
void SetClockDate(byte y, byte m, byte d)
{
  myRTC.setClockMode(false);  // set to 24h
  myRTC.setYear(y);
  year=y;
  fullYear=y+2000;
  myRTC.setMonth(m);
  month=m;
  myRTC.setDate(d);
  day=d;
  //= myRTC.setDoW(?);
}

// this function SETs the time from passed in variables
void SetClockTime(byte h, byte m, byte s)
{
  myRTC.setClockMode(false);  // set to 24h
  myRTC.setHour(h);
  hour=h;
  myRTC.setMinute(m);
  minute=m;
  myRTC.setSecond(s);
  second=s;
}

// this function SETs the date time from the above (global) variables
void SetClockDateTime()
{
  myRTC.setClockMode(false);  // set to 24h
  //setClockMode(true); // set to 12h
  myRTC.setYear(year);
  myRTC.setMonth(month);
  myRTC.setDate(day);
  myRTC.setDoW(dOW);
  myRTC.setHour(hour);
  myRTC.setMinute(minute);
  myRTC.setSecond(second);
}

String DateTimeString; // reserve global string

// Get Clock's Date & Time
void SetDateTimeString()
{
  DateTimeString = String("20");
  if (year<10)
    DateTimeString.concat("0");
  DateTimeString.concat(year);
  DateTimeString.concat("-");
  if (month<10)
    DateTimeString.concat("0");
  DateTimeString.concat(month);
  DateTimeString.concat("-");
  if (day<10)
    DateTimeString.concat("0");
  DateTimeString.concat(day);
  DateTimeString.concat(" ");  
  // Finally the hour, minute, and second
  if (hour<10)
    DateTimeString.concat("0");
  DateTimeString.concat(hour);
  DateTimeString.concat(":");
  if (minute<10)
    DateTimeString.concat("0");
  DateTimeString.concat(minute);
  DateTimeString.concat(":");
  if (second<10)
    DateTimeString.concat("0");
  DateTimeString.concat(second);
}

String DateTimeString_Prefix; // reserve global string

// Set Clock's Date & Time as a Prefix (assumes the variables have been updated).
// YYYY-MM-DD_HHMMSS_
void SetDateTimePrefix()
{
  DateTimeString_Prefix = String("20");
  if (year<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(year);
  DateTimeString_Prefix.concat("-");
  if (month<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(month);
  DateTimeString_Prefix.concat("-");
  if (day<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(day);
  DateTimeString_Prefix.concat("_");  
  // Finally the hour, minute, and second
  if (hour<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(hour);
  //DateTimeString_Prefix.concat(":");
  if (minute<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(minute);
  //DateTimeString_Prefix.concat(":");
  if (second<10)
    DateTimeString_Prefix.concat("0");
  DateTimeString_Prefix.concat(second);
  DateTimeString_Prefix.concat("_");  
}

// Show Clock's Date & Time
void PrintClockDateTime()
{
  // Start with the year
  Serial.print("20");
  if (year<10)
    Serial.print('0');
  Serial.print(year, DEC);
  Serial.print('-');
  
  // then the month
  if (month<10)
    Serial.print('0');
  Serial.print(month, DEC);
  Serial.print("-");
  
  // then the date
  if (day<10)
    Serial.print('0');
  Serial.print(day, DEC);
  Serial.print(" ");
  
  // and the day of the week
  //Serial.print(day_);
  int day_ = dOW % 7;
  Serial.print(wdays[day_]);
  Serial.print(" ");
  
  // Finally the hour, minute, and second
  if (hour<10)
    Serial.print('0');
  Serial.print(hour, DEC);
  Serial.print(":");
  if (minute<10)
    Serial.print('0');
  Serial.print(minute, DEC);
  Serial.print(":");
  if (second<10)
    Serial.print('0');
  Serial.print(second, DEC);
 
  // Add AM/PM indicator
  if (h12Flag) {
    if (pmFlag) {
      Serial.print(" PM ");
    } else {
      Serial.print(" AM ");
    }
  } else {
    Serial.print(" 24h ");
  }
 
  // Display the temperature
  //Serial.print("Temp=");
  //Serial.print(myRTC.getTemperature(), 2);
 
  // Tell whether the time is (likely to be) valid
  if (myRTC.oscillatorCheck()) {
    Serial.print(" O+");
  } else {
    Serial.print(" O-");
  }
/*
  // Indicate whether an alarm went off
  if (myRTC.checkIfAlarm(1)) {
    Serial.print(" A1!");
  }
 
  if (myRTC.checkIfAlarm(2)) {
    Serial.print(" A2!");
  }
 
  // New line on display
  Serial.println();
  
  // Display Alarm 1 information
  Serial.print("Alarm 1: ");
  myRTC.getA1Time(alarmDay, alarmHour, alarmMinute, alarmSecond, alarmBits, alarmDy, alarmH12Flag, alarmPmFlag);
  Serial.print(alarmDay, DEC);
  if (alarmDy) {
    Serial.print(" DoW");
  } else {
    Serial.print(" Date");
  }
  Serial.print(' ');
  Serial.print(alarmHour, DEC);
  Serial.print(' ');
  Serial.print(alarmMinute, DEC);
  Serial.print(' ');
  Serial.print(alarmSecond, DEC);
  Serial.print(' ');
  if (alarmH12Flag) {
    if (alarmPmFlag) {
      Serial.print("pm ");
    } else {
      Serial.print("am ");
    }
  }
  if (myRTC.checkAlarmEnabled(1)) {
    Serial.print("enabled");
  }
  Serial.println();
 
  // Display Alarm 2 information
  Serial.print("Alarm 2: ");
  myRTC.getA2Time(alarmDay, alarmHour, alarmMinute, alarmBits, alarmDy, alarmH12Flag, alarmPmFlag);
  Serial.print(alarmDay, DEC);
  if (alarmDy) {
    Serial.print(" DoW");
  } else {
    Serial.print(" Date");
  }
  Serial.print(" ");
  Serial.print(alarmHour, DEC);
  Serial.print(" ");
  Serial.print(alarmMinute, DEC);
  Serial.print(" ");
  if (alarmH12Flag) {
    if (alarmPmFlag) {
      Serial.print("pm");
    } else {
      Serial.print("am");
    }
  }
  if (myRTC.checkAlarmEnabled(2)) {
    Serial.print("enabled");
  }
 
  // display alarm bits
  Serial.println();
  Serial.print("Alarm bits: ");
  Serial.println(alarmBits, BIN);  
*/
}
