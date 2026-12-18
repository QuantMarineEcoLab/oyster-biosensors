# `oystercode` Project Architecture & Upload Guide

This guide shows the exact folder layout required for **`oystercode.ino`** and walks you through installing the dependencies, compiling, and uploading the code to your **Arduino Mega 2560** in both the **Arduino IDE** and **VS Code**.

---

## 1. Required Folder Architecture

The single most important rule for Arduino projects is that **the folder name must match the main `.ino` filename** (case-sensitive on Linux/macOS, and best practice on Windows). Keep all `.h` header files right next to `oystercode.ino`:

```text
oystercode/                           <-- MUST match "oystercode.ino" exactly
├── oystercode.ino                    <-- Main sketch (setup & loop)
├── Options.h                         <-- Hardware revision & feature switches
├── ClockFunctions.h                  <-- DS3231 Real-Time Clock helpers
├── Virtuino_Code.h                   <-- Bluetooth V-memory & command parser
├── BlueTooth_HC06_Config.h           <-- Optional one-time HC-06 setup tool
├── MyMux.h                           <-- CD74HC4051B multiplexer pin & address control
├── MySDcard.h                        <-- SdFat initialization & file backup helpers
└── LMT87.h                           <-- PROGMEM analog temperature lookup table
```

> **Optional (VS Code with PlatformIO):** If you use PlatformIO instead of the Arduino extension in VS Code, add a `platformio.ini` file inside the same `oystercode/` folder (see Section 4B below). The Arduino IDE simply ignores it.

---

## 2. Pre-Upload Configuration Checklist

Before hitting Upload, double-check these three settings in your files:

1. **Board Revision (`Options.h`)**
   Ensure **only one** of the two MUX wiring definitions is uncommented to match your PCB:
   * `#define S0_S1_S2_D2_D3_D4_Aug2024` (updated PCB)
   * `//#define S0_S1_S2_D4_D3_D2_Mar2024` (manual rework)
   Also confirm `BATTERY_VOLTAGE_ON_A8` and `TEMPERATURE_ON_A9` match your hardware.

2. **Bluetooth Reconfiguration Mode (`BlueTooth_HC06_Config.h`)**
   * For **normal datalogging**: Leave `//#define BLUETOOTH_RECONFIG_MODULE` **commented out**.
   * Only uncomment it for a one-time HC-06 rename/PIN/baud-rate setup (and make sure the HC-06 red LED is blinking / unpaired).

3. **Sensor Reading Mode (`oystercode.ino`)**
   * Ensure `#define READ_SENSOR_VALUES` is active and `//#define USE_RANDOM_SENSOR_VALUES` is commented out for real field deployments.
   * Keep `//#define WAIT_FOR_SERIAL_MONITOR` **commented out** for battery/offline deployment so the board doesn't stall waiting for a PC.

---

## 3. Required External Libraries

These libraries are **not** stored inside the `oystercode/` folder; they are installed once in your IDE:

| Library | Purpose |
| :--- | :--- |
| **SdFat** (by Bill Greiman) | SD card reading, writing, and long-filename backups |
| **DS3231** (by Andrew Wickert / NorthernWidget) | Real-Time Clock communication |
| **uUnixDate** (by Naguissa) | Converting calendar dates/times to Unix timestamps |
| `Wire` & `SPI` | Built into the Arduino core (no install needed) |

---

## 4. How to Compile and Upload

### Option A: Arduino IDE (1.8.x or 2.x)

1. **Open the sketch:** Launch Arduino IDE and go to **File → Open...**, then select `oystercode/oystercode.ino`. All `.h` files will automatically appear as tabs across the top.
2. **Install libraries:** Go to **Sketch → Include Library → Manage Libraries...** (or click the Library icon in IDE 2.x) and install **SdFat**, **DS3231**, and **uUnixDate**.
3. **Select board & port:**
   * **Tools → Board → Arduino AVR Boards → Arduino Mega or Mega 2560**
   * **Tools → Processor → ATmega2560 (Mega 2560)**
   * **Tools → Port →** Select the COM/USB port your Mega is plugged into.
4. **Verify & Upload:**
   * Click the **Checkmark (Verify)** button to compile and check for errors.
   * Click the **Right Arrow (Upload)** button to flash the board.
5. **View Serial Output (optional):** Open **Tools → Serial Monitor** and set the baud rate to **`115200`**.

---

### Option B: VS Code with PlatformIO Extension

1. **Create `platformio.ini`** inside your `oystercode/` folder with the following content:

```ini
[env:megaatmega2560]
platform = atmelavr
board = megaatmega2560
framework = arduino
monitor_speed = 115200

[platformio]
src_dir = .

lib_deps =
    greiman/SdFat @ ^2.2.2
    northernwidget/DS3231 @ ^1.1.2
    naguissa/uUnixDate @ ^1.0.2
```

2. **Open the folder:** In VS Code, go to **File → Open Folder...** and select the `oystercode/` folder. PlatformIO will automatically download the required libraries listed under `lib_deps`.
3. **Build & Upload:**
   * Click the **Checkmark (Build)** icon in the bottom status bar to compile.
   * Click the **Right Arrow (Upload)** icon to flash the Mega 2560.
   * Click the **Plug (Serial Monitor)** icon to view output at `115200` baud.

---

## 5. Quick Troubleshooting

* **"No such file or directory" for a `.h` file:** Double-check that all `.h` files are directly inside `oystercode/` (not in a nested subfolder unless you update the `#include` lines) and that spelling/capitalization matches exactly.
* **Sketch won't open in Arduino IDE:** Confirm the parent folder is named `oystercode`—exactly matching `oystercode.ino`.
* **Upload times out:** Make sure no Serial Monitor or other program is holding the COM port open, verify you selected **Arduino Mega or Mega 2560**, and try pressing the reset button briefly if the board appears hung.
* **Garbage text in Serial Monitor:** Confirm the Serial Monitor baud rate is set to **`115200`**.