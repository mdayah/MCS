# PPC - Plant Performance Company: PowerView Condenser Module (1989)

## Overview

Paper records, not a runnable system. Four scanned documents from his files cover a 1989
project with **Plant Performance Company** of Knoxville, Tennessee: a customized
**condenser performance monitor** for **Dayton Power & Light (DP&L)**, built on the company's
PowerView product, with operating data from DP&L's **J. M. Stuart Electric Generating Station**. It is the only engineering software in this archive, and it comes from his
first years of professional programming, alongside the start of PFC.

**Company:** Plant Performance Company, 200 Tech Center Drive, Knoxville, TN 37912 (an ESC company)

## System Classification

| Attribute | Value |
|-----------|-------|
| Type | Power plant performance monitoring (condenser module) |
| Language | QuickBASIC 4.0 |
| Hardware | MS-DOS PC with a Fluke 2289A Helios-I data acquisition front end |
| Era | 1989 |
| Status | Scans only; no machine-readable source survives |
| Client | Dayton Power & Light. The design notes are headed "DP&L", and his papers include J. M. Stuart Unit 4 log sheets from September 1989. The source's `UNITID 7` / "Grand Mountain" settings look like template or test values |

## Documents

| File | Pages | What it is |
|------|-------|------------|
| `1989-05 condenser monitor source.pdf` | 7 | Printouts of the definition and include files, stamped May 9, 1989 |
| `1989-11 design notes.pdf` | 7 | Handwritten design notes and screen sketches, stamped Nov 6-9, 1989 |
| `1989-09-05 J. M. Stuart Unit 4 log sheets.pdf` | 2 | DP&L hourly Periodic Log Sheets 1 and 2 for J. M. Stuart Unit 4, Sept 5, 1989 |
| `1989 PowerView brochure.pdf` | 4 | Vendor brochure for PowerView and PowerTest (John Fluke Mfg., 1989) |

## The Product

PowerView monitored a generating unit's efficiency in real time. The Helios-I front end read
100 to 1,500 temperature, pressure and flow channels, and the PC computed performance per
component: turbine, boiler, condenser, feedwater heaters, air heater, fans, pumps and cooling
tower, under a top-level **heat rate** module. Customers received ready-to-run systems with
commented QuickBASIC source.

## Architecture

Plain-text definition files (`.DFN`) are read at start-up; labelled `COMMON SHARED` blocks in
include files (`.LCB`) hold the shared state.

| File | Defines |
|------|---------|
| `SYSPARM.DFN` | Plant and unit IDs, scans per cycle, averaging, disk buffering, data drive |
| `CPMPARM.DFN` | 29 condenser parameters: tag, description, units, low/high limits |
| `CPMKBD.DFN` | Data-acquisition channel setup; this copy is a "keyboard input" test build that replaces the Helios channels with typed-in values |
| `CPMCALC.DFN` | Constants and the calculation procedure list |
| `DAS.LCB` | `TYPE dasparams` / `TYPE DASSystem` and the `/DAS/` common block |
| `DATABASE.LCB` | `TYPE paramdesc`, the `s()` data and `p()` parameter arrays in `/database/` |
| `FILELIST.LCB` | File IDs and input/output paths |

Data flows through two arrays: setup files fill `p()` (what each tag is, and which tags are
entered and stored), and the data-acquisition unit or keyboard fills `s()`, one record of
readings, which feeds the calculations, the display and the historical database.

## The Engineering

`CPMCALC.DFN` implements the **Heat Exchange Institute (HEI)** method for a divided
(east/west) condenser of 272,881 sq ft:

```
cvf    = SUM cvfe cvfv                     ' total circulating-water flow
cwtubv = DIV cvf cnxsec                    ' tube velocity
cntsat = TSATH2O cnbp                      ' saturation temp at backpressure
cnut   = UHEI cwit cwtubv cvel cntmc       ' theoretical heat transfer coefficient
cnlmtd = LMTD cwit cwot cntsat             ' log-mean temperature difference
cnua   = ULMTD cnduty cnlmtd cnarea        ' actual coefficient, U = Q / (A x LMTD)
cnacf  = DIV cnua cnut                     ' cleanliness factor
cnxbp  = XBP cnduty cnud cnarea cwit cwot  ' expected backpressure
cnhrdev = HRDEVCond1 cnbp cnxbp            ' heat rate deviation, Btu/kWh
```

It measures how much heat the cooling water actually removes, compares it with a clean
condenser of the same design, and reports a **cleanliness factor** and the **heat rate
penalty** that fouled tubes cost the plant, in Btu per kilowatt-hour.

## The Plant Data

The J. M. Stuart sheets are a day of hourly plant logs from DP&L's coal-fired station on the Ohio River at Aberdeen, Ohio. Sheet 1 records load, gross heat rate and **heat-rate deviation accounting** (the Btu/kWh cost of each departure from design: throttle and reheat temperature, backpressure, auxiliary power), with steam pressures, temperatures and flows. Sheet 2 records boiler air and gas temperatures, generation and auxiliary power, coal burned per mill (A–F), and an **hourly condenser average**: backpressure, hotwell temperature, and circulating-water inlet and outlet temperatures for sides A and B.

That condenser block is the input the module was built to compute from. Its two-sided circulating-water readings match the east/west tags in `CPMCALC.DFN`, and its heat-rate deviation is the module's headline output. The sheets date from two months before the November design notes: the kind of hand-tallied log the system was meant to automate.

## The Design Notes

The November notes plan the operator interface around that engine: a windowed, menu-driven
shell with an Alt-menu bar (ACCEPT, DELETE, CLEAR, PREV, NEXT, GOTO, FILE, WINDOWS, CALC,
EXIT), a data-entry screen, and pop-up views for trends, a spreadsheet grid of readings over
time, reports and a heat-rate process diagram. The November 8 flowchart spells out the menus:
FILE updates or retrieves a named set by range, WINDOWS switches between views, and the trend
screen has its own bar for axes, data and names.

## Whose Work

This was a team project, and the scans carry several hands:

- The first page of the design notes, "DP&L Key Areas", is initialed **MD**.
- The source files carry the initials **CWA** (1/4/89) and **dbh** (4/17/89), and the menu
  flowchart pages are signed **CWA 11/8/89**.
- The tag naming, `.LCB`/`.DFN` conventions and HEI routines follow Plant Performance's own
  product code and differ from his business software in this repository.

The most likely reading: the condenser engineering code came from Plant Performance's
team, and his part centred on the system's structure and front end, the area of the "Key
Areas" page he initialed. That is an inference from the documents, not a record of
attribution.
