*:*****************************************************************************
*:
*:        Program: D:\HOME\POST\O17\MACBCS\MA1SEM1\MRKSTAT2.PRG
*:
*:         System: MA1CB MARKSHEET
*:         Author: 
*:      Copyright (c) 1911, 
*:  Last modified: 07/17/104      4:16
*:
*:      Called by: MA1RMST.PRG                       
*:
*:      Documented 02/05/11 at 12:24               FoxDoc  version 2.10f
*:*****************************************************************************
***** PROC TO UPDATE THE SERIAL NO. COLLEGEWISE FOR MARKSHEETS & PASSING CERT.
para mp_flg
if mp_flg = 'P'
   repl pcno with pcno1
   pcno1 = pcno1 + 1
else
   repl mcno with mcno1
   mcno1 = mcno1 + 1
endif
**
return
*: EOF: MRKSTAT2.PRG
