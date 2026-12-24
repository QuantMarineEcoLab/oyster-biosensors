# Oyster Observers: Prioritized Problem List & Engineering Fixes

This report diagnoses why your system is experiencing **time skips in datalogging** and **heavy battery drain** during multi-month deployments, alongside the structural bugs identified in the code review. Every issue is ranked from **Critical** to **Nitpicky**, explained in plain English, and paired with two actionable solutions and exact code fixes.

## Tier 1: Critical (Directly Causes Battery Drain, Time Skips, or Data Loss)

### 1. The System Never Sleeps (Root Cause of Heavy Power Usage)

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** Right now, the Arduino Mega runs at 100% full speed 24 hours a day, 7 days a week—even when it is just waiting 15 seconds between sensor readings and no phone is connected. Furthermore, the HC-06 Bluetooth module is constantly broadcasting a radio signal like a lighthouse, and the Real-Time Clock (RTC) is being polled over wires every single second. Running a processor and a radio transmitter non-stop will drain a standard battery in days instead of months.

* **Fix A (Software Throttle / Deep Sleep when Phone is Disconnected):** When the Virtuino phone app is not connected (`VirtuinoActive == 0`), put the Arduino into low-power sleep mode (or slow down the loop) between sensor logging intervals. *(Note: Requires installing the `LowPower` library).*

  ```
  // In Oyster_2024_BT_rev3.ino (at the very bottom of loop())
  #include <LowPower.h> // Add at top of file
  
  // Replace the end of loop() with:
  if (VirtuinoActive == 0) {
    // Sleep for 8 seconds (or 1 second) at a time to save massive battery power
    // Note: Keep a physical wake-up button or wake periodically to check Bluetooth
    LowPower.powerDown(SLEEP_1S, ADC_OFF, BOD_OFF); 
  }
  
  ```

* **Fix B (Hardware Power-Gating for Bluetooth & Peripherals):** Use a spare digital pin and a transistor/MOSFET (or an unused Power Management channel) to completely cut power to the HC-06 Bluetooth module unless a magnetic reed switch (held to the outside of the waterproof box by a researcher) wakes it up.

  ```
  // In Oyster_2024_BT_rev3.ino
  #define BT_POWER_PIN 35
  #define REED_SWITCH_PIN 36 // External magnet switch on waterproof box
  
  // Inside loop():
  if (digitalRead(REED_SWITCH_PIN) == LOW) { // Magnet held to box
    digitalWrite(BT_POWER_PIN, HIGH);        // Turn ON Bluetooth module
    VirtuinoLastMillis = millis();           // Keep awake for 4+ seconds
  } else if (!VirtuinoActive) {
    digitalWrite(BT_POWER_PIN, LOW);         // Cut power to Bluetooth completely
  }
  
  ```

### 2. Blocking Delays & SD Card Re-Open Thrashing (Root Cause of Time Skips)

* **Target Files:** `Oyster_2024_BT_rev3.ino` and `MySDcard.h`

* **Plain-English Explanation:** Why are timestamps skipping rows in your log file? Every single second, the code runs `vDelay(2)` inside a loop 40 times (`8 addresses * 5 reads`), freezing the processor for nearly 0.1 seconds just to read sensors. Then, when it saves to the SD card (`Save_Data()`), it opens `data.txt`, writes one line, and closes it. As `data.txt` grows over months to thousands of lines, opening and closing the file forces the SD card to scan the entire file allocation table, which can take **over 1 to 3 seconds**—causing it to miss the next scheduled timestamp! Furthermore, if the SD card glitches, it stalls every cycle.

* **Fix A (Keep the SD File Open & Flush Periodically):** Open `data.txt` once in `Create_Header()`, keep it open, and use `file.flush()` every few rows instead of `file.open()` and `file.close()` on every single reading.

  ```
  // In Oyster_2024_BT_rev3.ino inside Save_Data()
  // Instead of file.open("data.txt", ...) and file.close() every time:
  if (!file.isOpen()) {
    if (!file.open("data.txt", O_WRONLY | O_CREAT | O_APPEND)) {
      SDcard_Ready = 0; // Stop trying if card is missing/broken so we don't stall!
      return;
    }
  }
  file.println(data_out);
  FileRowCnt++;
  if (FileRowCnt % 10 == 0) { // Only force-save to physical flash every 10 rows
    file.flush(); 
  }
  
  ```

* **Fix B (Create a New Daily File & Disable SD Retries on Failure):** Prevent `data.txt` from becoming massive over months by starting a new file every day at midnight (`YYYY-MM-DD_data.txt`), and immediately mark `SDcard_Ready = 0` if a write fails so the Arduino doesn't freeze trying to talk to a disconnected card.

  ```
  // In Oyster_2024_BT_rev3.ino inside Save_Data()
  else // open failed
  {
    SDcard_Ready = 0; // CRITICAL: Stop freezing the loop on subsequent cycles!
    vsMemoryWrite(255, F("SD Write Failed - Disabled."));
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_SD_STATUS, 0);
    viMemoryWrite(VIRTUINO_PIN_SYSTEM_SDCONFIRM, 0);
  }
  
  ```

### 3. Timer Drift & Timestamp Slippage (`CurrentMillis + Interval`)

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** When scheduling the next sensor save, the code says: *"Take the current time and add 15 seconds."* If writing to the SD card took 0.4 seconds, the next save happens at `15.4` seconds, then `30.8` seconds, slowly creeping forward until an entire timestamp second gets skipped. Worse, `Save_Data()` writes `rtc_timestamp`, which is only updated in a *different* `if` block (`NextClockUpdate`)—meaning the sensor save and the clock read are out of sync!

* **Fix A (Synchronize Saves Directly to the Real-Time Clock Seconds):** Instead of using the Arduino's internal `millis()` stopwatch for logging, trigger `Save_Data()` directly when the RTC's actual Unix timestamp hits an exact multiple of `PollingSeconds` (e.g., `:00`, `:15`, `:30`, `:45`).

  ```
  // In Oyster_2024_BT_rev3.ino inside loop()
  static uint32_t lastSavedTimestamp = 0;
  
  // Trigger save cleanly on exact RTC clock intervals (no drift ever!)
  if (SDcard_Ready == 1 && (rtc_timestamp % PollingSeconds == 0) && (rtc_timestamp != lastSavedTimestamp)) {
    lastSavedTimestamp = rtc_timestamp;
    Save_Data();
  }
  
  ```

* **Fix B (Use Fixed-Step Incrementing for `millis()` & Read RTC Inside `Save_Data()`):** Add `PollingSeconds * 1000` to the *scheduled* time rather than `CurrentMillis`, and force a fresh clock read right before writing a row.

  ```
  // In Oyster_2024_BT_rev3.ino inside loop()
  if ((CurrentMillis >= SensorsSaveNext) || flag_clock_rollover) {
    SensorsSaveNext += (1000UL * PollingSeconds); // Keeps exact cadence without drift
    GetClockDateTime(); // Ensure timestamp is 100% fresh at the moment of saving
    rtc_timestamp = uUnixDate(fullYear, month, day, hour, minute, second).timestamp();
    Save_Data();
  }
  
  ```

### 4. Memory Buffer Overflow When All 32 Sensors Are Active

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** The code reserves a temporary text box of `512` letters (`char data_out[512]`) to build each row of spreadsheet headers. If you turn on all 32 sensors and give them 15-letter names, the header text is over `600` letters long. Stuffing 600 letters into a 512-letter box spills over into adjacent memory, corrupting system variables and crashing the Arduino.

* **Fix A (Stream Directly to the SD Card Without a Buffer):** Instead of gluing all 32 sensor names into one giant `data_out` string in RAM, write each piece directly to the SD card one by one using `file.print()`. This uses **zero** extra memory and can never overflow.

  ```
  // In Oyster_2024_BT_rev3.ino inside Create_Header()
  if (file.open("data.txt", O_WRONLY | O_CREAT | O_APPEND)) {
    file.print(F("Unix Time\t"));
    #ifdef BATTERY_VOLTAGE_ON_A8
      file.print(F("B-Volts\t"));
    #endif
    #ifdef TEMPERATURE_ON_A9
      file.print(F("BoxTemp\t"));
    #endif
    for (int i = 0; i < 32; i++) {
      if (Sensors[i].Enabled) {
        file.print(Sensors[i].InternalLabel);
        file.print('-');
        file.print(Sensors[i].OtherLabel);
        file.print('\t');
      }
    }
    file.println(); // End the row
    file.close();
  }
  
  ```

* **Fix B (Increase Buffer Size & Use Safe Bounded Formatting):** Expand the character buffer to `1024` bytes and use `snprintf()` to guarantee the text can never exceed the box size.

  ```
  // In Oyster_2024_BT_rev3.ino inside Create_Header() and Save_Data()
  char data_out[1024]; // Doubled from 512 to safely hold all 32 full-length labels
  
  ```

## Tier 2: High Priority (Hardware Protection & Core Feature Bugs)

### 5. Circuit Breakers Accidentally Reset Into a Dead Short

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** If a submerged sensor cable gets damaged and shorts out, the power management chip trips 5 times and shuts down that group to save your battery. However, if a user presses "Save" in the Virtuino app, `EnableDisablePower_ForSensorGroups()` forcefully erases the `Deactivated` flag (`PwrMgt[p].Deactivated = 0;`) and turns electricity right back into the broken wire, draining the battery and risking hardware damage.

* **Fix A (Respect Permanent Over-Current Lockouts):** Only allow `EnableDisablePower_ForSensorGroups()` to turn on groups that haven't hit the 5-strike permanent fault limit.

  ```
  // In Oyster_2024_BT_rev3.ino inside EnableDisablePower_ForSensorGroups()
  for (int p = 0; p < 8; p++) {
    // Do NOT reset Deactivated if the circuit hit the 5-strike short-circuit limit!
    if (PwrMgt[p].OverCurrentCount >= 5) {
      continue; 
    }
    PwrMgt[p].Deactivated = 0;
    // ... rest of existing code ...
  
  ```

* **Fix B (Permanently Disable Faulted Sensors in Config):** When a circuit hits 5 over-current strikes, automatically set `Sensors[s].Enabled = 0` for all sensors in that group so they remain turned off until a human manually re-enables them.

  ```
  // In Oyster_2024_BT_rev3.ino inside loop() (where OverCurrentCount == 5)
  if (PwrMgt[i].OverCurrentCount >= 5) {
    PwrMgt[i].OverCurrentCount = 6;
    for (int s = PwrMgt[i].firstSensorIndex; s <= PwrMgt[i].lastSensorIndex; s++) {
      Sensors[s].Enabled = 0;     // Turn off sensor so Saving doesn't re-energize a short
      Sensors[s].PwrDisabled = 1;
    }
  }
  
  ```

### 6. Calibration Values Are Collected and Saved, But Never Used

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** The system allows you to calibrate each oyster sensor at `0mm`, `5mm`, `10mm`, and `15mm`, and saves those 4 voltages to the SD card. However, the developer left a `// TBD` comment where the actual math should go—so the system only ever logs raw voltage instead of actual oyster shell opening distance in millimeters.

* **Fix A (Add a Piecewise Linear Interpolation Helper Function):** Calculate the exact millimeter opening between whichever two calibration points the current voltage falls between.

  ```
  // Add above loop() in Oyster_2024_BT_rev3.ino
  float CalculateCalibratedMM(int idx, float volts) {
    // Check if calibration is uninitialized (-1 or negative)
    if (Sensors[idx].Calib[0] < 0) return volts; 
  
    // Determine if voltage goes UP or DOWN as distance increases
    bool ascending = (Sensors[idx].Calib[3] > Sensors[idx].Calib[0]);
    for (int bin = 0; bin < 3; bin++) {
      float v1 = Sensors[idx].Calib[bin];
      float v2 = Sensors[idx].Calib[bin + 1];
      if ((ascending && volts >= v1 && volts <= v2) || (!ascending && volts <= v1 && volts >= v2)) {
        float mm_start = bin * 5.0;
        return mm_start + ((volts - v1) / (v2 - v1)) * 5.0;
      }
    }
    return volts; // Fallback if outside 0-15mm range
  }
  
  ```

* **Fix B (Log Both Raw Voltage and Calibrated Value or Switch Based on Sensor Type):** Call the helper function inside `loop()` right after `analogRead()` and store it in `Sensors[sensor_index].LastCalibratedValue`.

  ```
  // In Oyster_2024_BT_rev3.ino inside loop() (replacing the // TBD comment)
  Sensors[sensor_index].LastValue = val * 5.0 / 1024.0;
  Sensors[sensor_index].LastCalibratedValue = CalculateCalibratedMM(sensor_index, Sensors[sensor_index].LastValue);
  
  ```

### 7. Corrupted `config.txt` Lines Can Crash the Board (`||` vs `&&`)

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** When reading `config.txt` from the SD card, the code checks if a line starts with a MUX letter between `'A'` and `'D'`. Because it accidentally used `||` (OR) instead of `&&` (AND), *every* character in the alphabet passes this test! A stray character like `'Z'` will cause the code to write into non-existent sensor slots (`Sensors[200]`), crashing the Arduino.

* **Fix A (Fix the Boolean Operator to `&&`):**

  ```
  // In Oyster_2024_BT_rev3.ino inside Read_ConfigCalib()
  // Change line: else if (mux>='A' || mux<='D')
  else if (mux >= 'A' && mux <= 'D')
  
  ```

* **Fix B (Add Explicit Array Bounds Guard Before Writing):**

  ```
  // In Oyster_2024_BT_rev3.ino inside Read_ConfigCalib()
  int index = mux * 8 + sensor;
  if (index >= 0 && index < 32 && line[2] == ';') // Guarantees index is strictly 0..31
  
  ```

## Tier 3: Medium Priority (Multi-Month Stability & Performance)

### 8. Long-Term RAM Fragmentation from `String` Objects

* **Target Files:** `Oyster_2024_BT_rev3.ino` and `Virtuino_Code.h`

* **Plain-English Explanation:** Every time `Save_Data()` runs, it calls `String(battery_voltage)` and `String(Sensors[i].LastValue)` up to 35 times. Over weeks and months, creating and destroying tiny `String` objects fragments the Arduino Mega's 8KB of RAM like Swiss cheese until the board freezes.

* **Fix A (Use `dtostrf()` and `ultoa()` Instead of `String()` in `Save_Data()`):** Convert numbers directly into character buffers without touching dynamic heap memory.

  ```
  // In Oyster_2024_BT_rev3.ino inside Save_Data()
  char numBuf[16];
  ultoa(rtc_timestamp, numBuf, 10);
  strcat(data_out, numBuf);
  strcat(data_out, "\t");
  
  // For floats (battery, temp, sensors):
  dtostrf(Sensors[i].LastValue, 1, 3, numBuf); // 3 decimal places
  strcat(data_out, numBuf);
  strcat(data_out, "\t");
  
  ```

* **Fix B (Enable a Watchdog Timer to Auto-Recover from Freezes):** If RAM fragmentation or a cosmic ray ever freezes the Arduino in the field, a hardware Watchdog Timer will automatically reboot the board after 8 seconds of inactivity so you don't lose months of data.

  ```
  // At top of Oyster_2024_BT_rev3.ino
  #include <avr/wdt.h>
  
  // At the end of setup():
  wdt_enable(WDTO_8S); // Reboot if loop() ever freezes for > 8 seconds
  
  // At the very top of loop():
  wdt_reset(); // "Pet the dog" to prove the system is still alive
  
  ```

### 9. Wasted Power Driving Unused Multiplexers & ADC Pins

* **Target Files:** `MyMux.h` and `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** In `MyMux_Setup()`, all 4 Multiplexer chips are permanently turned ON (`LOW`) at boot, even if zero sensors are plugged into MUX D. Additionally, the loop reads all 8 MUX addresses even if an entire MUX group is turned off.

* **Fix A (Only Enable MUX Chips That Have Active Sensors):** Check if any sensors on a MUX are enabled before pulling its `ENABLE` pin `LOW`.

  ```
  // In MyMux.h (add helper function)
  void MyMux_SetEnable(uint8_t muxIndex, bool enable) {
    uint8_t pins[4] = {MY_MUX_U40_ENABLE_1, MY_MUX_U30_ENABLE_0, MY_MUX_U60_ENABLE_3, MY_MUX_U50_ENABLE_2};
    digitalWrite(pins[muxIndex], enable ? LOW : HIGH); // Active LOW
  }
  
  ```

* **Fix B (Skip `vDelay(2)` If No Sensors on That Address Are Enabled):** In `loop()`, check if at least one of the 4 sensors at address `a` is enabled before switching the MUX address and waiting 2 milliseconds.

  ```
  // In Oyster_2024_BT_rev3.ino inside loop()
  for (int a = 0; a < 8; a++) {
    bool anyEnabled = false;
    for (int m = 0; m < 4; m++) {
      if (Sensors[8 * m + a].Enabled && !Sensors[8 * m + a].PwrDisabled) anyEnabled = true;
    }
    if (!anyEnabled) continue; // Skip address entirely if all 4 sensors are off!
    MyMux_SetAddress(a);
    vDelay(2);
    // ... read sensors ...
  }
  
  ```

### 10. Misleading Code Comment & Pin State When Disabling Power Groups

* **Target File:** `Oyster_2024_BT_rev3.ino`

* **Plain-English Explanation:** In `EnableDisablePower_ForSensorGroups()`, when a group has no active sensors, it sets `digitalWrite(PwrMgt[p].EnablePin, LOW); // turn power ON`. While `LOW` turns power OFF, the comment says "turn power ON," and more importantly, the code never checks if a power group is enabled *before* reading `StatusPin` in `loop()`.

* **Fix A (Fix Comment & Reset `OverCurrentCount` Cleanly):**

  ```
  // In Oyster_2024_BT_rev3.ino inside EnableDisablePower_ForSensorGroups()
  else {
    PwrMgt[p].PwrMgt_Active = 0; // turn OFF - no sensors in this group are active
    digitalWrite(PwrMgt[p].EnablePin, LOW); // turn power OFF
    for (int s = PwrMgt[p].firstSensorIndex; s <= PwrMgt[p].lastSensorIndex; s++)
      Sensors[s].PwrDisabled = 1;
  }
  
  ```

* **Fix B (Reduce SPI Clock Speed if SD Card Errors Occur on Long Wires):** `MySDcard.h` sets `#define SPI_CLOCK SD_SCK_MHZ(50)`, but an Arduino Mega runs at 16 MHz (max 8 MHz SPI) and jumper wires to an SD breakout board often cause silent data corruption at max speed.

  ```
  // In MySDcard.h
  #define SPI_CLOCK SD_SCK_MHZ(4) // 4 MHz is rock-solid on Arduino Mega wiring
  
  ```

## Tier 4: Nitpicky (Code Hygiene, IDE Compatibility & Readability)

### 11. Missing `#pragma once` Header Guards in `.h` Files

* **Target Files:** `Options.h`, `ClockFunctions.h`, `Virtuino_Code.h`, `BlueTooth_HC06_Config.h`, `MyMux.h`, `MySDcard.h`, `LMT87.h`

* **Plain-English Explanation:** If two files accidentally `#include` the same `.h` file, VS Code / PlatformIO and Arduino IDE will throw "multiple definition" compiler errors. Adding `#pragma once` at the top of every `.h` file tells the compiler to only read each file once.

* **Fix A (Add `#pragma once` to Line 1 of Every `.h` File):**

  ```
  // Line 1 of Options.h, MyMux.h, MySDcard.h, ClockFunctions.h, LMT87.h, Virtuino_Code.h, BlueTooth_HC06_Config.h
  #pragma once
  #include <Arduino.h>
  
  ```

* **Fix B (Use Traditional `#ifndef` Include Guards):**

  ```
  // Example for Options.h
  #ifndef OPTIONS_H
  #define OPTIONS_H
  // ... existing file contents ...
  #endif
  
  ```

### 12. Unused Variables, Typos in Serial Logs & Dead Code

* **Target Files:** `Oyster_2024_BT_rev3.ino`, `ClockFunctions.h`, `BlueTooth_HC06_Config.h`

* **Plain-English Explanation:** There are duplicate global string declarations (`DateTimeStr` vs `DateTimeString` in `ClockFunctions.h`), unused variables (`EightBits`, `prev_EightBits`, `LoopCnt` taking up RAM), and typos in log messages (`"BuadRate"`). Cleaning these up frees precious RAM and makes debugging logs cleaner.

* **Fix A (Remove Unused Globals & Fix Typos):**

  ```
  // In ClockFunctions.h: Remove unused 'String DateTimeStr;'
  // In BlueTooth_HC06_Config.h: Change "BuadRate" -> "BaudRate"
  
  ```

* **Fix B (Wrap Debug Variables Inside `#ifdef` Preprocessor Blocks):**

  ```
  // In Oyster_2024_BT_rev3.ino
  #ifdef SHOW_PWR_MGT_LIGHT_SHOW
    unsigned long EightBits = 0;
    unsigned long prev_EightBits = 0;
  #endif
  
  ```