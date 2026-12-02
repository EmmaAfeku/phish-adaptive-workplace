# Settings log
Record every change to 04_analysis/settings.R: date, setting, old value, new value, reason.

| Date | Setting | Old | New | Reason |
|---|---|---|---|---|
| 2026-11-11 | Arm assignment in the live form | Blocks of 4 by role and device (proposal) | Simple randomisation, `once(random())` in KoboToolbox | Deviation: KoboToolbox cannot keep blocks. Check balance at the pilot and midpoint. The main model adjusts for role and device |
