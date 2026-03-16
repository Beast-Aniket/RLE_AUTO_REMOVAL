SET STEP Off
SET TALK OFF
SET ECHO OFF
SET PRINT OFF
SET DATE TO BRITISH
**** TO PRINT BLACK-COLOUR PASSING CERTIFICATES

PUBLIC SEM2,R,SRNO,ORDI,MCOLL,ECOLL

STORE 0 TO SEM2,R,SRNO,ORDI,MCNT,MCOLL,PCNO1
PUBLIC SEM2,R,SRNO,ORDI,exam,mfile,M_COLL
PUBLIC EXAM,EXAM_TITLE,EXAM_PERIOD,RSLT_DATE,S_COLL,E_COLL,S_SEAT,E_SEAT,S_SRNO
STORE 0 TO S_COLL,E_COLL,S_SEAT,E_SEAT,S_SRNO,ECOLL
EO = 'E'
NRW='N'
EXAM        = SPACE(3)
EXAM_TITLE  = SPACE(20)
EXAM_PERIOD = SPACE(20)
RSLT_DATE   = SPACE(20)
***
STORE 0 TO SEM2,R,SRNO,ORDI,MCNT,M_COLL,S_COLL
exam = space(3)
mfile = space(6)
mrp=' '
mrseat=0
***
rev = space(18)
as = 'A'
EXAM="BA6"
EXAM_PERIOD="MARCH 2025"
RSLT_DATE  ="MAY 22, 2025"
s_srno = 1
*6831
SET DEVICE TO SCREEN
CLEAR
@ 3,10 SAY '(N)ORMAL/(R)R MARKSHEET ? ' GET NRW PICT "!"
@ 4,10   SAY  "EXAM_NAME(3 Chars.)"
@ 4,35   GET  EXAM PICT '!!!'
@ 5,10   SAY  "EXAM_PERIOD"
@ 5,35   GET  EXAM_PERIOD
@ 6,10   SAY  "RESULT_DATE"
@ 6,35   GET  RSLT_DATE
***
@ 7,10 say '(R)EPRINT/(F)IRST PRINT ' GET MRP PICT '!' VALID MRP $ 'RF'
READ
IF MRP = 'R'
   REPL ALL D1 WITH ' ' FOR D1='g'
   DO WHILE MRSEAT # 99999
      @ 8,10 SAY 'ENTER THE SEAT NO. ' GET  MRSEAT PICT '99999'
      READ
      mfile = upper(exam)+"MRK.DBF"
      SELE 1
      USE &Mfile
      LOCA FOR MRSEAT = SEAT_NO
      IF !FOUND()
         @ 20,0 CLEAR
         @ 20,10 SAY 'WRONG SEAT NO. ENTERED'
         WAIT
         @ 20,0 CLEAR TO 21,79
         LOOP 
      ENDIF
      REPL D1 WITH 'g'
   ENDDO
   USE
ELSE
@ 8,10   SAY  "START COLL"
@ 8,35   GET  S_COLL  PICT '9999'
@ 9,10   SAY  'END COLLEGE'
@ 9,35   GET  ECOLL PICT '9999'
@10,10   SAY 'Do you want to print All/Selected [A/S]' get AS pict '!'
ENDIF


*****
@ 11,10 SAY "R(E)V/(O)LD " GET EO PICT "!" VALID EO $ 'EO'
@ 13,10 SAY "ENTER STARTING PRINTED SERIAL NO : " GET PCNO1 PICT '999999' VALID PCNO1 > 0
read
if as = 'S'
@11,10   SAY  "START SEAT_NO"
@11,35   GET  S_SEAT
@12,10   SAY  "SR_NO"
@12,35   GET  S_SRNO
@13,10   SAY  "END SEAT_NO"
@13,35   GET  E_SEAT
@15,10   SAY  "Print file is PASS*.(Exam)BSC"
read
endif
mfile = upper(exam)+"MRK.DBF"
if eo = 'E'
   cors = '(SEM.-VI)(CBCGS)'
**   cors = '(SEM.-VI)(CBCS)'
else
   cors = '(OLD COURSE)'
endif

SELE 1
USE &Mfile
DO CASE
   CASE EXAM="LB1".OR.EXAM="LB2".OR.EXAM="LB3"
                INDE ON SCH+STR(coll_no)+ str(seat_no,8) TO CLST
   OTHERWISE
                INDE ON STR(coll_no)+ str(seat_no,8) TO CLST
ENDCASE
USE &MFILE INDE clst
*USE REVAL INDE CLST
**SET STEP ON
IF MRP#'R'
  DO MRKSTAT1
ENDIF
DO CASE
   CASE SUBSTR(EXAM,3,1)='6'
        IF NRW='N'    
           SET FILTER TO FREM = '    ' .AND. RSLT $ ('DISP') .AND. RES=SPACE(3) &&& .AND. RP#' '
        ELSE
           SET FILT TO RES='RLE'
        ENDIF
   CASE EXAM="BSC" .OR. EXAM='FE2'
        SET FILTER TO FREM = '    ' .AND. RSLT $ ('ISP') .AND. RES=SPACE(3)
   case exam="LB1" .OR. EXAM='LB2' .OR. EXAM='LB3'
        SET FILTER TO SCH = EO.AND.FREM = ' ' .AND. RSLT $ ('ISP') .AND. RES=SPACE(3)
ENDCASE
GO TOP

SELE 2
USE BE8BRN

SELE 1
GO TOP
IF S_COLL = 0
   S_COLL = COLL_NO
ENDIF

set prin to 'PASS'+ALLTRIM(str(s_coll))+'.'+UPPER(EXAM)
**SET PRINT TO
SET DEVI TO PRINT
*SET PRINT ON
SRNO=1
*** required for intermediate printing ***
***SRNO = 15
if as = 'A'
        IF EXAM = 'LB1' .OR. EXAM='LB2' .OR. EXAM='LB3'
           seek str(S_COLL)
    ELSE
           seek str(S_COLL)
        ENDIF
else
   SEEK STR(S_COLL)+STR(S_SEAT,8)     &&&TO BE REMOVED
   SRNO = S_SRNO
endif
**
r = 7      &&8
IF EXAM = 'LB1' .OR. EXAM='LB2' .OR. EXAM='LB3' .OR. EXAM='FE2'
 if eo ='E'
   rev = '(CBSGS)'
 ENDIF
 IF EO = 'O'
   REV = '(OLD COURSE)'
 ENDIF
endif
GO TOP
IF MRP='R'
**   SET FILT TO DUMMY='g'
**   GO TOP
ENDIF   
MCOLL = COLL_NO
DO WHILE .NOT. EOF()
*****5,51,97
R = R+2
@ r,0     say CHR(27)+CHR(120)+CHR(4)   && SJK-ocr a 24/05/1994
*   @ R,03 SAY "NO: "
*   @ R,07 SAY SEAT_NO FUNCTION 'L' PICT '99999'

   IF RP#' '
       @ R,04  SAY "CCFR:"
   ELSE
       @ R,05  SAY "CCF:"
   ENDIF

*   @ R,05  SAY "CCF:"
*   @ R,4 SAY "CCFR:"
*  @ R,27 SAY "CCFRV:"
   @ R,9 SAY coll_no FUNCTION "L" PICT "9999"
   @ R,13 SAY ":"
   IF MRP='R'
      @ R,14 SAY A->PSR FUNCTION "L" PICT "9999"   
   ELSE
     @ R,14 SAY SRNO FUNCTION "L" PICT "9999"
***      @ R,14 SAY PSR FUNCTION "L" PICT "9999"
   ENDIF
   SRNO = SRNO + 1

   n = 0
   if .not. eof()
             SKIP
             IF MCOLL # COLL_NO
               ?mcoll,srno-1
                SRNO = 1
                MCOLL = COLL_NO
             ENDIF
*           @ R,50 SAY "NO: "
*           @ R,54 SAY SEAT_NO FUNCTION 'L' PICT '99999'

		   IF RP#' '
		       @ R,63  SAY "CCFR:"
		   ELSE
		       @ R,64  SAY "CCF:"
		   ENDIF

*            @ R,64 SAY "CCF:"
*           @ R,63 SAY "CCFR:"
*           @ R,74 SAY "CCFRV:"
            @ R,68 SAY coll_no FUNCTION "L" PICT "9999"
            @ R,72 SAY ":"
		    IF MRP='R'
			   @ R,73 SAY A->PSR FUNCTION "L" PICT "9999"   
  		    ELSE
               @ R,73 SAY SRNO FUNCTION "L" PICT "9999"
***               @ R,72 SAY PSR FUNCTION "L" PICT "9999"
            ENDIF   
            SRNO = SRNO + 1

        n = 1
   endif
*   if .not. eof()
*               SKIP
*             IF MCOLL # COLL_NO
*               ?mcoll,srno-1
*                SRNO = 1
*                MCOLL = COLL_NO
*             ENDIF
*           @ R,96 SAY "NO: "
*           @ R,100 SAY SEAT_NO FUNCTION 'L' PICT '99999'
*           @ R,97  SAY "CCF:"
*           @ R,118 SAY "CCFR:"
*           @ R,115 SAY "CCFRV:"
*               @ R,101 SAY coll_no FUNCTION "L" PICT "999"
*            @ R,104 SAY ":"
*            @ R,105 SAY SRNO FUNCTION "L" PICT "99999"
*           SRNO = SRNO + 1
*        n = 2
*   endif
                SKIP -n

 *  r = r +8
**    R = R+5

*** New line for NO.  - SJK - 30/05/1994
@ r+1,0     say CHR(27)+CHR(120)+CHR(6)   && SJK-DP 24/05/1994

            @ R+1,05 SAY "NO: "
            @ R+1,9 SAY A->SEAT_NO  PICT '########'
            n = 0
         if .not. eof()
            SKIP
            @ R+1,64 SAY "NO: "
            @ R+1,68 SAY A->SEAT_NO  PICT '########'
           n = 1
         ENDIF
*        if .not. eof()
*           SKIP
*           @ R+1,97 SAY "NO: "
*           @ R+1,101 SAY A->SEAT_NO FUNCTION 'L' PICT '99999'
*           n = 2
*         ENDIF
      SKIP -N
*** SJK - 30/05/1994

**    R = R+5
*****    R = R+10
    R = R+10
**** second line
@ r,0     say CHR(27)+CHR(120)+CHR(1)   && SJK-GOTHIC 24/05/1994
    IF SEX = 2
      @ R,5 SAY "/"
    ENDIF
    @ R,7 SAY NAME
    if .not. eof()
        skip
        IF SEX = 2
           @ R,64 SAY "/"
        ENDIF
        @ R,66 SAY NAME
                n= 1
    endif

*    if .not. eof()
*        skip
*       IF SEX = 2
*          @ R,95 SAY "/"
*       ENDIF
*       @ R,97 SAY NAME
*       n = 2
*    endif
    SKIP -N

*****
    R = R + 2
**     r = r + 3
@ r,0     say CHR(27)+CHR(120)+CHR(6)   && SJK-DP 24/05/1994
    DO CASE
       CASE SUBSTR(EXAM,3,1) = '6'
                @ R,5  SAY "   " &&&PASSED THE B.E.  "
       CASE EXAM = 'BSC'
            @ R,4  SAY "PASSED THE B.Sc. DEGREE "
            CASE EXAM='LB2'
                @ R,5 SAY "PASSED THE SECOND LL.B.(GENERAL)/"   &&/LL.B. EXAMINATION"
       CASE  EXAM='FE2'
            @ R,5 SAY "PASSED THE FIRST YEAR ENGINEERING "
    ENDCASE

        n = 0
    if .not. eof()
        skip
    DO CASE
       CASE SUBSTR(EXAM,3,1) = '6'
*****                @ R,64  SAY "PASSED THE B.E. "
       CASE EXAM = 'BSC'
         @ R,64 SAY "PASSED THE B.Sc. DEGREE "
            CASE EXAM='LB2'
        @ R,64 SAY "PASSED THE SECOND LL.B.(GENERAL)/"   &&/LL.B. EXAMINATION"
       CASE  EXAM='FE2'
        @ R,64 SAY "PASSED THE FIRST YEAR ENGINEERING "
    ENDCASE

        n = 1
    endif
*    if .not. eof()
*        skip
*    DO CASE
*       CASE EXAM = 'BCM'
*       @ R,97 SAY "PASSED THE B.COM. DEGREE "
*       CASE EXAM = 'BSC'
*       @ R,97 SAY "PASSED THE B.Sc. DEGREE "
*    ENDCASE
*
*        n = 2
*    endif
    skip -n
************SLD

do case
    CASE EXAM='LB2'
       @ R+1,2 SAY "LL.B. "+TRIM(REV)+" EXAMINATION"
    CASE SUBSTR(EXAM,3,1) = '6'
       SELE 2
       LOCA FOR BRCH_CD=EXAM
       IF EXAM='ET8'
          @ R+1,2 SAY 'PASSED THE '+SUBSTR(ALLTRIM(BRCH_NAM),1,27)   &&BPB29
       ELSE
          @ R+1,2 SAY 'PASSED THE '+ALLTRIM(BRCH_NAM)
       ENDIF
       SELE 1

ENDCASE
        n = 0

         if .not. eof()
            SKIP
          do case
             CASE EXAM='LB2'
                 @ R+1,61 SAY "LL.B. "+TRIM(REV)+" EXAMINATION"
         CASE SUBSTR(EXAM,3,1) = '6'
	       SELE 2
	       LOCA FOR BRCH_CD=EXAM
       IF EXAM='ET8'
           @ R+1,61 SAY 'PASSED THE '+SUBSTR(ALLTRIM(BRCH_NAM),1,27)   &&BPB29
       ELSE
	       @ R+1,61 SAY 'PASSED THE '+ALLTRIM(BRCH_NAM)
	   ENDIF    
	       SELE 1

          endcase
        n = 1
         endif
        SKIP -N
*********SLD
*****
    R = R + 2  
    IF EXAM='ET8'
       @ R,2  SAY SUBSTR(ALLTRIM(B->BRCH_NAM),28,20)+' '+CORS    &&&&+" DEGREE EXAMINATION"    &&30,18BPB
       @ R,61 SAY SUBSTR(ALLTRIM(B->BRCH_NAM),28,20)+' '+CORS    &&&&+" DEGREE EXAMINATION"    &&30,18BPB
    ELSE
       @ R,2  SAY CORS+ " DEGREE EXAMINATION"
       @ R,61 SAY CORS+ " DEGREE EXAMINATION"
   ENDIF       
    IF EXAM='ET8'
       @ R+1,2  SAY "DEGREE EXAMINATION"
       @ R+1,61 SAY "DEGREE EXAMINATION"
    ENDIF
**	       R=R+1
**    @ R,13 SAY " "    &&EXAMINATION
    n = 0
    if .not. eof()
        skip
  **      @ R,60 SAY " "       &&EXAMINATION"
        n = 1
    endif
*    if .not. eof()
*       skip
*       @ R,106 SAY " "        &&EXAMINATION"
*       n = 2
*    endif
    skip -n

*****
**    R = R + 7
****    R = R + 5
    R = R + 3
****5,51,97 subtract 3 to get correct position
***S        @ R,28 SAY RTRIM(EXAM_PERIOD) &&+" AND WAS PLACED IN THE"
***S        n = 0
***S    if .not. eof()
***S***S        skip
***S    @ R,87 SAY RTRIM(EXAM_PERIOD) &&+" AND WAS PLACED IN THE"
***S        n = 1
***S    endif
***S*    if .not. eof()
***S*        skip
***S*        @ R,94 SAY RTRIM(EXAM_PERIOD)+" AND WAS PLACED IN THE"
***S*        n = 2
***S*    endif
***S    skip -n

***********
   R = R + 2
*@ r,0     say CHR(27)+CHR(120)+CHR(1)   && SJK-GOTHIC 24/05/1994
     @ R,2  SAY EXAM_PERIOD + " WITH " + TRANS((A->CGPI+A->CLS_43),'99.99') + ' CGPI.'

      n = 0

   if .not. eof()
      skip
     @ R,61  SAY EXAM_PERIOD + " WITH " + TRANS((A->CGPI+A->CLS_43),'99.99') + ' CGPI.'
      n = 1
   endif
   skip -n
************************

*******SLD
@ r+1,0     say CHR(27)+CHR(120)+CHR(1)   && SJK-GOTHIC 24/05/1994
      DO CASE

        CASE RSLT = "I" .AND. FREM = "     "  .AND. RES="   "
***           @ R+1,5 SAY "FIRST CLASS."

        CASE RSLT = "D" .AND. FREM = "     "  .AND. RES="   "
***           @ R+1,5 SAY "FIRST CLASS WITH DISTINCTION."

        CASE RSLT = "S" .AND. FREM = "     "   .AND. RES="   "
***           @ R+1,5 SAY "SECOND CLASS."

        CASE RSLT = "P" .AND. FREM = "     "   .AND. RES="   "
**           @ R+1,5 SAY A->CGPI
**           @ R+1,5 SAY "PASS CLASS."
      ENDCASE

      n = 0

   if .not. eof()
      skip

      DO CASE

        CASE RSLT = "I" .AND. FREM = "     "   .AND. RES="   "
**           @ R+1,64 SAY "FIRST CLASS."

        CASE RSLT = "D" .AND. FREM = "     "  .AND. RES="   "
**           @ R+1,64 SAY "FIRST CLASS WITH DISTINCTION."

        CASE RSLT = "S" .AND. FREM = "     "   .AND. RES="   "
**           @ R+1,64 SAY "SECOND CLASS."

        CASE RSLT = "P" .AND. FREM = "     "   .AND. RES="   "
**           @ R+1,64 SAY "PASS CLASS."

      ENDCASE

      n = 1
   endif


    SKIP -N
*******SLD
   R = R + 4   && 5 BPB
**    r = r + 2
@ r,0     say CHR(27)+CHR(120)+CHR(6)   && SJK-DP 24/05/1994
      DO MRKSTAT2 WITH 'P'
   IF SEX = 2
     @ R,5 SAY "/ - FEMALE"
   ENDIF
   n = 0
   if .not. eof()
        skip
      DO MRKSTAT2 WITH 'P'
        IF SEX = 2
           @ R,64 SAY "/ - FEMALE"
        ENDIF
        n = 1
   endif

*   if .not. eof()
*        skip
*
*       IF SEX = 2
*          @ R,96 SAY "/ - FEMALE"
*       ENDIF
*        N = 2
*   endif
   skip -N

*****
***   R = R + 2
r= r + 1

   R = R + 1  &&& 3 BPB
@ r,0     say CHR(27)+CHR(120)+CHR(4)   && SJK-OCR A 24/05/1994

**   @ R,4 SAY RTRIM(A->RL_DATE)
   @ R,4 SAY RTRIM(RSLT_DATE)
   n = 0

  if .not. eof()
        skip
**        @ R,64 SAY RTRIM(A->RL_DATE)
        @ R,64 SAY RTRIM(RSLT_DATE)
        n = 1
   endif
*   if .not. eof()
*        skip
*       @ R,96 SAY RTRIM(RSLT_DATE)
*        n = 2
*   endif
   if .not. eof()
      skip
   endif
   if eof()
      eject
 set print to
      retu
   endif
   IF MCOLL # COLL_NO
               ?mcoll,srno-1
      SRNO = 1
      MCOLL = COLL_NO
   ENDIF

**   R = R + 12
   r = r + 9  &&7BPB     &&&SUJ8


   MCNT = MCNT + 1

   IF coll_no > ECOLL.AND.MRP#'R'
  * IF MCNT < 2
  *  GO TOP
  *  WAIT
 
     EXIT
   ENDIF

if as = 'S'.AND.MRP#'R'
  IF SEAT_NO > E_SEAT
     EXIT
  ENDIF
endif

ENDDO
EJECT
**@ r+2,0     say CHR(27)+CHR(120)+CHR(3)   && SJK-Draft 24/05/1994
SET PRIN TO
SET DEVICE TO SCREEN
CLOSE ALL
