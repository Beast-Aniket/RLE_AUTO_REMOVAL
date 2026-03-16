SET DELE ON

clos all
clea
set talk OFF

public m_coll,mcol
store 1 to C,cntr1,cntr2
mprd = "MARCH 2025"
sele 1
use CHILE
**USE BCMMRK
index on str(coll_no)+str(seat_no) to lk


sele 4
use BA6col
inde on coll_no to COLL
set filt to coll_no>0
GO TOP

set prin to "MST_LIST.TXT"
set devi to prin

sele 1
pgno=0
go top
mcoll=coll_no

do pghead  &&&
do while !eof()
**    do pghead
***    do col
***    mcoll = a->coll_no
***    mcoll_name = mcol
    do while ((coll_no = mcoll) .and. (.not. eof()))
       if prow() > 52
          do pgfoot
          eject
          do pghead
          C = 1
       endif
       do detail
       sele 1
       cntr1 = cntr1 + 1     &&& TOTAL COUNT
       IF RSLT='P'           &&& PASS COUNT
         cntr2 = cntr2 + 1
       ENDIF
       skip
    enddo
    C = 1
    do pgfoot1
    cntr1 = 1
    cntr2 = 1
    mcoll = a->coll_no
    do pghead  &&&
enddo
eject
set print to
close all
return


**************************
procedure pghead
**eject
pgno = pgno + 1
@ prow()+2,6 say "LIST OF SEAT NO.S OF PRINTED MARKSHEETS & PASSING FOR B.COM.(ACC. & FIN.) (SEM.-VI)(CBCS)(10CR) EXAM. HELD IN "+ mprd
**@ prow(),148 say "PAGE : "
**@ prow(),155 say pgno pict "99999"
do col
@ prow()+1,20 say "COLLEGE: "
@ prow(),29 say a.coll_no pict "9999"
@ prow(),34 say alltrim(substr(d->coll_name,1,75))
@ prow()+1,5 say repl('-',125)
sele 1
return


**************************
proc detail
sele 1
IF C = 1
   @ PROW()+2,7 SAY SEAT_NO
   IF RSLT='P'
     @ PROW(),15 SAY "("+RSLT+")"
   ENDIF
ELSE
   @ PROW(),C*12-4 SAY SEAT_NO
   IF RSLT='P'
     @ PROW(),C*12+4 SAY "("+RSLT+")"
   ENDIF
ENDIF
C = C + 1
IF C > 10  &&&&15
   C = 1
ENDIF
sele 1
return


**************************
proc pgfoot
@ prow()+1,5 say repl('-',125)
return


**************************
proc pgfoot1
@ prow()+2,15 say "Total Marksheet Count : "+ALLTRIM(STR(cntr1-1))
@ prow(),51 say "Total Passing Count : "+ALLTRIM(STR(cntr2-1))
@ prow()+1,5 say repl('-',125)
@ prow()+1,1 say " "
@ prow()+1,1 say " "
return


**************************
proc col
mcol=' '
sele 4
**seek a->coll_no
seek mcoll
IF FOUND()
  mcol = (s_name)
ENDIF
return
