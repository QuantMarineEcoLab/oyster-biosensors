

// *************  !!!!!!!!!!!!!!! *******************
// only ONE of the next TWO defines MUST be active (S0_S1_S2_D2_D3_D4_Aug2024 or S0_S1_S2_D4_D3_D2_Mar2024)
// this difference is due to the manual wiring (used for the Mar2024 re-work to avoid using Rx0 and Tx0)
//  and the updated PCB for Aug2024 which required different pins be used to avoid crossing PCB trace lines.
//#define S0_S1_S2_D2_D3_D4_Aug2024
#define S0_S1_S2_D4_D3_D2_Mar2024
// *************  !!!!!!!!!!!!!!! *******************

// Are we collecting the Battery Voltage on pin A8?  If not, comment out the line below
#define BATTERY_VOLTAGE_ON_A8
// Only 4.2V batteries supported!

// Are we collecting the temperature on pin A9?  If not, comment out the line below
#define TEMPERATURE_ON_A9
// LMT87 Analog Temperature Sensors
