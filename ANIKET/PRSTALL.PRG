****** PRSTALL.PRG
****** PROGRAM FOR PRESS STATEMENT
****** DATES:20/6/2007,17/06/2007,3/06/2008

SET DATE BRITISH
SET ECHO OFF
SET TALK OFF
SET DELE ON
set talk off


public m_cl,m_class,r,c,DET_FLG,PGNO,EXAM_NO
PUBLIC EXAM,EXAM_TITLE,EXAM_PERIOD,RSLT_DATE,DS,FILE,D

public I,S,P,F,ATKT,RR,RS1,RCC,RTW,ADC,ABS,TOTAL,ADMIT,APPEARED,PPER,RL,RIMP,RPV

store 0 to I,S,P,F,ATKT,RR,RS1,RCC,RTW,ADC,ABS,TOTAL,ADMIT,APPEARED,PPER

store 0 to r,c,m_cl,DET_FLG,PGNO,RL,RIMP,RPV,D
store space(1) to m_class
store space(3) to EXAM_NO
EXAM        = SPACE(3)
EXAM_TITLE  = SPACE(20)
EXAM_PERIOD = SPACE(20)
RSLT_DATE   = SPACE(20)
DS          = SPACE(1)
FILE        = SPACE(6)

EXAM='BA6'
EXAM_NO = "2C00456"
EXAM_PERIOD='DECEMBER 2020'
rslt_date = 'MARCH 10, 2021'


SET DEVICE TO SCREEN
CLEAR
@ 5,10   SAY  "EXAM_NAME(3 Chars.)"
@ 5,35   GET  EXAM
@ 6,10   SAY  "EXAM_PERIOD"
@ 6,35   GET  EXAM_PERIOD
@ 7,10   SAY  "RESULT_DATE"
@ 7,35   GET  RSLT_DATE
@ 8,10 SAY "EXAM NO : "
@ 8,35 GET EXAM_NO 
*@ 8,10   SAY  "DETAIL(D)/SUMMARY(S)"
*@ 8,35   GET  DS
READ

file = EXAM+"MRK.DBF"
**file = "BF6PRST.DBF"

SELE 1
USE &FILE
INdE ON STR(SEAT_NO) TO SEAT2
USE &FILE INDE SEAT2

M_CL = 0
PGNO = 1

SET PRIN TO "PRST.TXT"
SET DEVI TO PRIN
EJECT

DO EXAM_TITLE
DO TITLE1
DO TITLE

*IF EXAM = "MB1" .OR. EXAM = "MB2" .OR EXAM = "MB3"
*   DO MBBS
*ELSE 
*   DO REMAIN
*ENDIF

IF EXAM = "BED" 
   M_CL = 0
ELSE
   M_CL = 1
ENDIF

*PROCEDURE REMAIN
DO WHILE .T.
   SET FILT TO
   GO TOP
?M_CL
   DO CASE
      CASE M_CL = 0 .AND. EXAM = "BED"
           M_CLASS = "D"
           set filter to rslt = m_class .AND. FREM = "     " .AND. (RES='   ')
           go top

      CASE M_CL = 1
           M_CLASS = "I"
           set filter to rslt = m_class .AND. (FREM = "     ") .AND. (RES='   ')
           go top

      CASE M_CL = 2
*		  ?I	
           M_CLASS = "S"
           set filter to rslt = m_class .AND. (FREM = "     " ) .AND. (RES='   ')
           go top

      CASE M_CL = 3
*		  ?S	
         *  SET STEP ON
           M_CLASS = "P"
           set filter to rslt = m_class .AND. (FREM = "     " ) .AND. (RES='   ')
           go top

      CASE M_CL = 4  
*		  ?P	
*           SET STEP ON
           M_CLASS = "F"
           DO CASE 
              CASE (EXAM = "FE2" .OR. EXAM="LB2" .OR. EXAM="LB1") 
                   set filter to rslt = m_class .AND. FREM = "ATKT "  .AND.  RES='   '
                   GO TOP
              OTHERWISE
                   SET FILT TO RSLT = M_CLASS  .AND. (FREM = "   " .OR. FREM="12   " .OR.  FREM="21   " .OR.  FREM="22   " )  .AND. (RES='   ')
                   go top
           ENDCASE

      CASE M_CL = 5
*		  ?F	
           set filter to RES = "RR" 
           GO TOP
                   
      CASE M_CL = 6
*		  ?RR
           set filter to RES = "RCC" 
           go top

      CASE M_CL = 7 &&.AND. (EXAM = "TBA" .OR. EXAM="BA6" .OR. EXAM="BSC" .OR. EXAM="FE2" .OR. EXAM="LB2")
*           SET STEP ON
*		  ?RCC
           set filter to (RES = "R12" .OR. RES = "R21" .OR. RES = "R22" .OR. RES='RLE') .AND. FREM#"PPR" .AND. FREM#'NULL'
           go top

      CASE M_CL = 8   && CLASS IMPROVEMENT
*		  ?RL
**           set filter to RES = "R* " 
           SET FILT TO FREM='NULL'
           go top

      CASE M_CL = 9

           set filter to RES = "RPV" 
           go top

      CASE M_CL = 10
              SET FILT TO  ((RSLT = "A" .AND. (FREM = "ABS" .OR. FREM="12   " .OR. FREM="21   ".OR. FREM="22   " .OR. FREM = '  ' )) .OR. FREM='PPR') .AND. substr(RES,1,1)#'R'
 ***          Set filter to (FREM="NULL" .OR. (RSLT = "A" .AND. (FREM = "ABS  " .OR. FREM="12   " .OR. FREM="21   ".OR. FREM="22   "))) .AND. substr(RES,1,1)#'R' 
           go top

      CASE M_CL = 11
           SET FILTER TO FREM='ADC  '
           GO TOP

*      CASE M_CL = 10       && Only for M.A.I
 *          set filter to RES = "R26" 
  *         go top

    ENDCASE
    DET_FLG = 0
    IF M_CL = 4 .AND. EXAM = "FE2"
       DO TITLE
    ENDIF
    IF M_CL > 4
       IF M_CL > 6 .AND. EXAM = "BED"
       ELSE
          DO TITLE
       ENDIF
    ENDIF
    IF M_CL > 6 .AND. EXAM = "BED"
    ELSE
       DO TITLE2
    ENDIF
    DO WHILE .NOT. EOF()
**       IF ((PROW() > 60) .AND. (C = 1))
       IF ((PROW() > 65) .AND. (C = 1))
           @ PROW()+1,65 SAY "CONTD..."+STR(PGNO+1,3)
           EJECT
           PGNO = PGNO + 1
           DO TITLE1
           DO TITLE
           DO TITLE2
       ENDIF

       IF (M_CL = 4 .or. m_cl=8 .OR. M_CL>= 10) .AND. (EXAM # "FE2" .OR. EXAM#"LB2" .OR. EXAM#"LB1") 

       ELSE

          DO DETAIL

       ENDIF
       DO SUM
       SKIP
    ENDDO 
    IF M_CL > 6 .AND. EXAM = "BED"
       DET_FLG = 1
    ENDIF
    IF DET_FLG = 0
       @ PROW()+2,10 SAY "NIL"
    ENDIF
*       @ PROW()+1,1 SAY REPL("-",78)
    M_CL = M_CL + 1
    IF M_CL > 11
*       SET PRINT TO
*       SET PRINT TO "LPRSUM.TXT"
*       SET DEVI TO PRIN
     if prow() > 0
       @ PROW()+1,65 SAY "CONTD..."+STR(PGNO+1,3)
       EJECT
       PGNO = PGNO + 1
     endif
       DO SUM_PRT
       SET PRINT TO
       CLOSE ALL
       EXIT
    ENDIF
ENDDO
SET DEVI TO SCREE
CLOSE ALL
RETU

PROCEDURE TITLE1
IF PROW() > 50
   EJECT 
   PGNO = PGNO + 1
ENDIF
IF PGNO = 1
**   @ prow(),60 say   "SECOND HALF 2010"
   @ prow(),60 say   "SECOND HALF 2018"   
   @ PROW()+1,65 SAY "("
*   @ PROW(),66 SAY LTRIM(RTRIM(STR(EXAM_NO,3)))+")"
   @ PROW(),66 SAY TRANS(EXAM_NO,'999')+')'
   @ PROW()+1,25 SAY "UNIVERSITY OF MUMBAI"
   @ PROW()+2,10  SAY "RESULTS OF THE "+RTRIM(EXAM_TITLE)+" EXAMINATION HELD IN "+RTRIM(EXAM_PERIOD)
   @ PROW()+1,5  SAY REPL("-",80)
ELSE
   @ PROW(),40   SAY "."
   @ PROW(),41   SAY RTRIM(LTRIM(STR(PGNO,3)))+"."
 
ENDIF
RETU

PROCEDURE TITLE
DO CASE
   CASE M_CL <= 3
        @ PROW()+2,10 SAY "The following candidates are declared successful at the"
        @ PROW()+1,10 SAY RTRIM(EXAM_TITLE)+" examination held in "+RTRIM(EXAM_PERIOD)

  
   CASE M_CL = 4 .AND. (EXAM = "LB1" .OR. EXAM = "LB2" .OR. EXAM = "FE2")
        @ PROW()+2,10 SAY "The following unsuccessful candidates are allowed to keep terms "
       IF EXAM = "LB1"
        @ PROW()+1,10 SAY "for SECOND LL.B course as per rules : "
       ENDIF
       IF EXAM = "LB2"
        @ PROW()+1,10 SAY "for THIRD LL.B course as per rules : "
       ENDIF 
       IF EXAM = "FE2"
        @ PROW()+1,10 SAY "for S.E.(SEM III) course as per rules : "
       ENDIF

   CASE M_CL = 5
        @ PROW()+2,10 SAY "The results of the following candidates are held in reserve at the "
        @ PROW()+1,10 SAY RTRIM(EXAM_TITLE)+" examination held in "+RTRIM(EXAM_PERIOD)

   CASE M_CL = 6
        @ PROW()+2,10 SAY "The results of the following candidates are held in reserve under O.5050 : "
***        @ PROW()+1,10 SAY RTRIM(EXAM_TITLE)+" examination held in "+RTRIM(EXAM_PERIOD)+" under O.220 : "

   CASE M_CL = 7 .AND. (EXAM = "TBA" .OR. EXAM="BA6" .OR. EXAM="BSC" .OR. EXAM="FE2" .OR. EXAM="LB2")
        @ PROW()+2,10 SAY "The results of the following candidates are held in reserve "
       if exam ="TBA" .OR. EXAM="BA6" .OR. EXAM="BSC"
        @ PROW()+1,10 SAY "as they have not passed the F.Y. / S.Y. examination"
       ENDIF 
       IF EXAM = "FE2" .OR.EXAM="LB2"
        @ PROW()+1,10 SAY "as they have not passed Lower examination"
       ENDIF

*   CASE M_CL = 8  && null
*        @ PROW()+2,10 SAY "The results of the following candidates are held in reserve "
*        @ PROW()+1,10 SAY "as they have appeard for Improvement Of Class"

   CASE M_CL = 9
        @ PROW()+2,10 SAY "The results of the following candidates are held in reserve "
        @ PROW()+1,10 SAY "as their admission to the examination is Provisional"

*  IF EXAM = "MA1"
*   CASE M_CL = 10
*        @ PROW()+2,10 SAY "The results of the following candidates whose cases fall under 0.2260"
*        @ PROW()+1,10 SAY "will be declared with M.A.(PART II) DEGREE examination"
*  ENDIF

ENDCASE
RETU

PROC TITLE2
IF EXAM # "MC1" .OR. EXAM # "MA1"
do case
   CASE M_CL = 0 .AND. EXAM="BED"
        @ PROW()+2,10 SAY "FIRST Class With DISTINCTION : "
   case m_cl=1
        @ prow()+2,10 say "FIRST Class : "
   case m_cl=2
        @ prow()+2,10 say "SECOND Class : "
   case m_cl=3
        @ prow()+2,10 say "PASS Class : "
ENDCASE

ENDIF
do case

  case (M_CL = 4 .OR. M_CL > 6) .AND. (EXAM = "BED" )
        DET_FLG = 1
  case (M_CL = 4 .OR. M_CL>=10) .AND. (EXAM = "BA6")
        DET_FLG = 1
  OTHERWISE
        @ prow()+1,10   SAY "Nos. : "
ENDCASE
C = 1
RETU

PROCEDURE DETAIL
DET_FLG = 1
IF C = 1
   @ PROW()+2,C*8 SAY SEAT_NO
ELSE
   @ PROW(),C*8 SAY SEAT_NO
ENDIF
C = C + 1
IF C > 9
   C = 1
ENDIF
RETU

procedure EXAM_TITLE
DO CASE
   CASE EXAM = "BA6"
         EXAM_TITLE = "B.Com.(Accounting & Finance) (SEM-VI)(C.B.C.S.)"   &&(THREE YEAR INTEGRATED COURSE) "
   CASE EXAM = "BED"
         EXAM_TITLE = "B.ED (REVISED - FULL TIME) DEGREE COURSE "
   CASE EXAM = "BSC"
         EXAM_TITLE = "T.Y.B.Sc. (THREE YEAR INTEGRATED COURSE) "
   CASE EXAM = "TBA"
         EXAM_TITLE = "T.Y.B.A. (THREE YEAR INTEGRATED COURSE) "
   CASE EXAM = "MA1"
         EXAM_TITLE = "M.A. (PART I) "
   CASE EXAM = "MA2"
         EXAM_TITLE = "M.A. (PART II) DEGREE"
   CASE EXAM = "MC1"
         EXAM_TITLE = "M.COM. (PART I)"
   CASE EXAM = "MC2"
         EXAM_TITLE = "M.COM. (PART II) DEGREE"
   CASE EXAM = "MS1"
         EXAM_TITLE = "M.SC. (PART I) "
   CASE EXAM = "MS2"
         EXAM_TITLE = "M.SC (PART II) DEGREE"
   CASE EXAM = "FE2"
         EXAM_TITLE = "FIRST YEAR ENGINEERING (SEM II) "
   CASE EXAM = "MB1"
         EXAM_TITLE = "FIRST M.B.,B.S. "
   CASE EXAM = "MB2"
         EXAM_TITLE = "SECOND M.B.,B.S. "
   CASE EXAM = "MB3"
         EXAM_TITLE = "THIRD M.B.,B.S. "
   CASE EXAM = "LB1"
         EXAM_TITLE = "FIRST LL.B. "
   CASE EXAM = "LB2"
         EXAM_TITLE = "SECOND LL.B. "
   CASE EXAM = "LB3"
         EXAM_TITLE = "LL.B. DEGREE"
ENDCASE

PROCEDURE SUM
   DO CASE
      CASE M_CL = 0 .AND. EXAM = "BED"
           D = D + 1
      CASE M_CL = 1
           I = I + 1
      CASE M_CL = 2
           S = S + 1
      CASE M_CL = 3
           P = P + 1
      CASE M_CL = 4 .AND. (EXAM # "FE2" .OR. EXAM#"LB2" .OR. EXAM#"LB3") 
           F = F + 1
      CASE M_CL = 4  .AND. (EXAM = "FE2" .OR. EXAM="LB2" .OR. EXAM="LB3") 
           ATKT = ATKT + 1
      CASE M_CL = 5 
           RR = RR + 1
      CASE M_CL = 6
           RCC = RCC + 1
      CASE M_CL = 7 .AND. (EXAM = "TBA" .OR. EXAM="BA6" .OR. EXAM="BSC" .OR. EXAM="FE2" .OR. EXAM="LB2") 
           RL = RL + 1
      CASE M_CL = 8
           RIMP = RIMP + 1  &&NULL
      CASE M_CL = 9
           RPV = RPV + 1
      CASE M_CL = 10
           ABS = ABS + 1
      CASE M_CL = 11
           ADC = ADC+1
    ENDCASE
RETU

PROCEDURE SUM_PRT
*EJECT
@ PROW(),40   SAY "."
@ PROW(),41   SAY RTRIM(LTRIM(STR(PGNO,3)))+"."
*@ PROW()+2,1  SAY "DATE : "+RSLT_DATE
@ prow(),60 say   "SECOND HALF 2018"
**@ prow(),60 say   "SECOND HALF 2012"

**@ PROW()+1,65 SAY "("
**@ PROW(),66 SAY EXAM_NO
@ PROW(),64 SAY "("+EXAM_NO+")"
@ PROW()+2,30   SAY "UNIVERSITY OF MUMBAI"
@ PROW()+2,12  SAY "RESULT STATISTICS OF THE "+RTRIM(EXAM_TITLE)
@ PROW()+1,21  SAY "EXAMINATION HELD IN "+RTRIM(EXAM_PERIOD)
@ PROW()+1,1  SAY REPL("-",80)

TOTAL = D + I + S + P + F + ATKT + RR + RCC + RL + RIMP + RPV + ABS+ADC
?TOTAL
@ PROW()+2,10  SAY "NUMBER OF CANDIDATES REGISTERED : "
@ PROW(),45   SAY TOTAL PICT "99999"
IF ADC > 0
@ PROW()+2,10  SAY "ADMISSION CANCELLED             : "
@ PROW(),45   SAY  ADC   PICT  "99999"
ENDIF
@ PROW()+2,10  SAY "ADMITTED                        : "
ADMIT = TOTAL - ADC
@ PROW(),45   SAY ADMIT PICT "99999"
@ PROW()+2,10  SAY "ABSENT                          : "
@ PROW(),45   SAY ABS PICT "99999"
@ PROW()+2,10  SAY "APPEARED                        : "
APPEARED = ADMIT - ABS
@ PROW(),45   SAY APPEARED  PICT "99999"

IF EXAM ="BED"
**@ PROW()+2,10  SAY "FIRST CLASS WITH DISTINCTION    : "
**@ PROW(),45   SAY D   PICT "99999"
ENDIF
**@ PROW()+2,10  SAY "FIRST CLASS                     : "
**@ PROW(),45   SAY I   PICT "99999"
**@ PROW()+2,10  SAY "SECOND CLASS                    : "
**@ PROW(),45   SAY S   PICT "99999"
@ PROW()+2,10  SAY "PASSED                          : "
@ PROW(),45   SAY P   PICT "99999"
IF  (EXAM = "FE2" .OR. EXAM="LB2" .OR. EXAM="LB3") 
@ PROW()+2,10  SAY "ATKT                            : "
@ PROW(),45   SAY ATKT PICT "99999"
ENDIF
@ PROW()+2,10  SAY "FAILED                          : "
@ PROW(),45   SAY F   PICT "99999"
@ PROW()+2,10  SAY "RR                              : "
@ PROW(),45   SAY RR  PICT "99999"
@ PROW()+2,10  SAY "RCC                             : "
@ PROW(),45   SAY RCC PICT "99999"
IF (EXAM = "TBA" .OR. EXAM="BA6" .OR. EXAM="BSC" .OR. EXAM="FE2" .OR. EXAM="LB2") 
@ PROW()+2,10  SAY "RLE                             : "
@ PROW(),45   SAY RL PICT "99999"
ENDIF
IF RIMP > 0
@ PROW()+2,10  SAY "NULL                            : "
@ PROW(),45   SAY RIMP  PICT "99999"
ENDIF
IF RPV > 0
@ PROW()+2,10  SAY "RPROV                           : "
@ PROW(),45   SAY RPV   PICT "99999"
ENDIF

@ PROW()+2,10  SAY "PASS PERCENTAGE                 : "
PPER = ((D + I + S + P) * 100) / (APPEARED - (RR+RCC+RL+RIMP+RPV))
@ PROW(),45     SAY PPER PICT "9999.99"
@ PROW(),53     SAY "%"
@ PROW()+5,58  SAY "Dr. VINOD P. PATIL"
@ PROW()+1,5  SAY "MUMBAI-400 098"
@ PROW(),63   SAY "DIRECTOR"
@ PROW()+1,5  SAY RSLT_DATE
@ PROW(),51   SAY "BOARD OF EXAMINATIONS & EVALUATION"

EJECT     
RETURN