/* 
 * This code provides simple functions to control & read the Mux boards for the Oyster Observers Project. 
 * The Arduino Pins used for each Mux must be defined below to match the PCB we are using, which plugs into the Mega.
 * 
 * The CD74HC4051B MUX has the following pins
 *    1 CH A4 IN/OUT I/O Channel 4 in/out
 *    2 CH A6 IN/OUT I/O Channel 6 in/out
 *    3 COM OUT/IN I/O Common out/in
 *    4 CH A7 IN/OUT I/O Channel 7 in/out
 *    5 CH A5 IN/OUT I/O Channel 5 in/out
 *    6 E I Enable Channels (Active Low). See Table 1.
 *    7 VEE — Negative power input
 *    8 GND — Ground
 *    9 S2 I Channel select 2. See Table 1.
 *   10 S1 I Channel select 1. See Table 1.
 *   11 S0 I Channel select 0. See Table 1.
 *   12 CH A3 IN/OUT I/O Channel 3 in/out
 *   13 CH A0 IN/OUT I/O Channel 0 in/out
 *   14 CH A1 IN/OUT I/O Channel 1 in/out
 *   15 CH A2 IN/OUT I/O Channel 2 in/out
 *   16 VCC — Positive power input
 *   
 *   The S0,S1,S2 address pins are all wired to the same Arduino pins for all four Muxes: 
 *      S0 = D4
 *      S1 = D3
 *      S2 = D2
 *      
 *      ATTENTION: we learned that D0 and D1 are not functional digital pins in the Arduino platforms.
 *      If the Serial Monitor is being used, then these pins will not work! 
 *      Not using the Serial Monitor makes debugging very difficult...  Therefore, we changed the pins being used for the MUX address.
 *      
 *    The In/Out pins are hardwired to the sensors (no corresponding Arduino pin).
 *    The Power & Ground pins are hardwired to power and ground on the Arduino.
 *    That leaves only the Enable pin and the Common in/out pin for each Mux that vary:
 *      Mux 30 Enable: 47
 *      Mux 30 Common: A15
 *      Mux 40 Enable: 49
 *      Mux 40 Common: A14
 *      Mux 50 Enable: 29
 *      Mux 50 Common: A12
 *      Mux 60 Enable: 31
 *      Mux 60 Common: A13
 *      
 *    The Common outputs are wired into one of the ADC pins of the Arduino.
 *    The ADC reading is done by the main code directly.
 *    Currently, enabling and disabling the MUXes is not being done; they are left enabled all the time.
 *    
 *    Since we have four MUXes which all share the same address pins, 
 *    there is an efficiency to:
 *    (a) set the address
 *    (b) read that output from each MUX.
 *    (c) change the address and repeat
 *    
 *    For useful information about analog pins see: https://docs.arduino.cc/learn/microcontrollers/analog-input/
 *    
 *    
 */
// the following defines are all based on the wiring of the PCB (not something that should change)
// ONE of the next two defines MUST be active (S0_S1_S2_D2_D3_D4_Aug2024 or S0_S1_S2_D4_D3_D2_Mar2024)
// this difference is due to the manual wiring (used for the Mar2024 re-work to avoid using Rx0 and Tx0)
//  and the updated PCB for Aug2024 which required different pins be used to avoid crossing PCB trace lines.
#ifdef S0_S1_S2_D4_D3_D2_Mar2024 
  #define MY_MUX_S0 4
  #define MY_MUX_S1 3
  #define MY_MUX_S2 2
#endif
#ifdef S0_S1_S2_D2_D3_D4_Aug2024
  #define MY_MUX_S0 2
  #define MY_MUX_S1 3
  #define MY_MUX_S2 4
#endif

#define MY_MUX_U30_ENABLE_0 47
#define MY_MUX_U40_ENABLE_1 49
#define MY_MUX_U50_ENABLE_2 29
#define MY_MUX_U60_ENABLE_3 31

#define MY_MUX_U30_ANALOG_IN_0 A15
#define MY_MUX_U40_ANALOG_IN_1 A14
#define MY_MUX_U50_ANALOG_IN_2 A12
#define MY_MUX_U60_ANALOG_IN_3 A13

void MyMux_Setup()
{
  //Set the OUTPUT Pin type for each pin the MUXes are using (address and enable).
  //analog pins
  // INPUT_PULLUP changes the value a little, but may handle long signal lines better  (something to test)
  pinMode(MY_MUX_U30_ANALOG_IN_0, INPUT);
  pinMode(MY_MUX_U40_ANALOG_IN_1, INPUT);
  pinMode(MY_MUX_U50_ANALOG_IN_2, INPUT);
  pinMode(MY_MUX_U60_ANALOG_IN_3, INPUT);
  
  //SHARED address pins
  pinMode(MY_MUX_S0, OUTPUT);
  pinMode(MY_MUX_S1, OUTPUT);
  pinMode(MY_MUX_S2, OUTPUT);

  //enable pins
  pinMode(MY_MUX_U30_ENABLE_0, OUTPUT);
  pinMode(MY_MUX_U40_ENABLE_1, OUTPUT);
  pinMode(MY_MUX_U50_ENABLE_2, OUTPUT);
  pinMode(MY_MUX_U60_ENABLE_3, OUTPUT);

  //Enable the MUXes
  digitalWrite(MY_MUX_U30_ENABLE_0, LOW);  // enable the MUX (active low)
  digitalWrite(MY_MUX_U40_ENABLE_1, LOW);  // enable the MUX (active low)
  digitalWrite(MY_MUX_U50_ENABLE_2, LOW);  // enable the MUX (active low)
  digitalWrite(MY_MUX_U60_ENABLE_3, LOW);  // enable the MUX (active low)
}

void MyMux_SetAddress(int addr)
{
  // Note: the switch for S0_S1_S2_D4_D3_D2_Mar2024 vs. S0_S1_S2_D2_D3_D4_Aug2024 is done in the defines for the address pins
  if ( (addr & 1) == 1 )
    digitalWrite(MY_MUX_S0, HIGH);  // set address pin 0
  else
    digitalWrite(MY_MUX_S0, LOW);  // set address pin 0

  if ( (addr & 2) == 2 )
    digitalWrite(MY_MUX_S1, HIGH);  // set address pin 1
  else
    digitalWrite(MY_MUX_S1, LOW);  // set address pin 1

  if ( (addr & 4) == 4 )
    digitalWrite(MY_MUX_S2, HIGH);  // set address pin 2
  else
    digitalWrite(MY_MUX_S2, LOW);  // set address pin 2
}

// Reading the Common Value is be done in the main code. 
// Part of each sensor's setup is setting the Analog pin that the sensor uses.
