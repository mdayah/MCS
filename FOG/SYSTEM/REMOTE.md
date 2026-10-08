# REMOTE.EXE — store remote-support menu (1993)

`REMOTE.EXE` (40,706 bytes, dated 1993-07-15) is a small compiled BASIC program that sits beside the rent-to-own store system. Its source (`REMOTE.BAS`) did not survive; this note reconstructs what it does from the strings in the executable. Unlike the binary-format `.BAS` files elsewhere in the archive, a compiled `.EXE` cannot be turned back into BASIC.

## What it is

A four-item menu, drawn from the store system's NOVA screen library (`RTO.SLB`) with the MicroHelp runtime, that hands the store PC to **pcAnywhere for DOS** (installed on the store machine in `\anyWhere`, not part of this archive):

| Menu item | Runs | Meaning |
|---|---|---|
| Home Office | `awHost -m=d -n=<home office number>` | The store PC becomes a pcAnywhere host and dials the company's home office |
| MCS Service | `awHost -m=d -n=<Micro Computer Services number>` | It dials Michel Dayah's own line, so he can take control of the store PC to repair data or software |
| Answer Phone | `awHost -m=w` | It waits for an incoming call, so the home office or MCS can dial in |
| Quit to RTO | `RTO.EXE` (from `\Rentals\System`) | Back to the rent-to-own program |

The phone numbers are compiled into the executable; they are omitted here.

## Why it matters

It is how one person supported a chain of rent-to-own stores spread across East Tennessee. A clerk picked "MCS Service", the store's modem called his, and he worked on the store PC remotely. His 2001 service invoices record exactly this kind of work across store numbers in the 20s and 30s: repairing corrupted data files, fixing date problems, shipping replacement video cards, and help "with pcAnywhere connections". The rent-to-own program also launches pcAnywhere's remote side and a Procomm Plus paging script directly (see `CODE_TOUR.md`).
