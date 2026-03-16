*:*****************************************************************************
*:
*:        Program: F:\HOME\POST\O11\MA1\MRKSTAT1.PRG
*:
*:         System: marksheet
*:         Author: sap
*:      Copyright (c) 1911, ccf
*:  Last modified: 06/07/107     13:40
*:
*:      Called by: MA1MST.PRG                        
*:
*:          Calls: SPACE()            (function  in ?)
*:               : EOF()              (function  in ?)
*:
*:      Documented 04/25/11 at 11:43               FoxDoc  version 2.10f
*:*****************************************************************************
***** PROC TO UPDATE THE SERIAL NO. COLLEGEWISE FOR MARKSHEETS & PASSING CERT.
sele 1
go top
if nrw = 'R'  && RLOW
   set filter to (rslt # "A" .and. frem # "ADC") .and. (res = 'RPV') .and. frem#"NULL"
   ** for reserve **   set filter to (rslt # "A" .and. frem # "ADC") .and. (res = 'R12' .or. res='R21' .or. res='RPV') .and. frem#"NULL" .AND. DUMMY = 'Z'
else
   set filter to (rslt # "A" .and. frem # "ADC") .and. res = space(3) .and. frem#"NULL"   &&.and. coll_no >=139
endif
go top
**if msr >0 .and. psr > 0
**   return
**endif
do while !eof()
   m.col = coll_no
   msr1 = 1
   psr1 = 1
   
   do while m.col= coll_no .and. !eof()
      if rslt # 'F'
         repl psr with psr1
         psr1 = psr1 + 1
      endif
      repl msr with msr1
      msr1 = msr1 + 1
      skip
   enddo
enddo
return
*: EOF: MRKSTAT1.PRG
