mdate = "OCTOBER 29, 2020"
mexam = "Third Year B.Com. (A&F)(Semester-VI) (CBCS)"
mper  = "OCTOBER 2020"

sele 1
use BA6MRK
inde on str(coll_no)+str(seat_no) to BCMMRK
***USE BCMMRK INDE BCMMRK

set filter to p1_cd#0 .and. frem = space(4)  .and. res = space(3) .AND. RSLT $ 'PF'
***SET FILTER TO P1_CD#0 .AND. ((FREM = SPACE(4)) .OR. (FREM = "ATKT")) .AND. RES = SPACE(3) .AND. RSLT = 'F'   && .and. coll_no >=139
*SET FILT TO RES='RPV'
** set filt to seat_no=5970 .OR. SEAT_NO = 5014 .OR. SEAT_NO = 5476
go top

sele 2
use BA6SUB
index on sub_CD to x
go top

SELE 3
USE MSTSTR
ZAP

SELE 4
USE LOWER
ZAP
*
SELE 5
USE BA6COL
sele 1
* set filt to seat_no=1912 OR SEAT_NO=1927 OR SEAT_NO=1991 OR SEAT_NO=1993
** set filt to seat_no=1912 OR SEAT_NO=1911 OR SEAT_NO=1976 OR SEAT_NO=1378
* set filt to SEAT_NO=1976 OR SEAT_NO=1378
***set filt to seat_no=3232
***SET FILTER TO P1_CD#0 .AND. ((FREM = SPACE(4)) .OR. (FREM = "ATKT")) .AND. RES = SPACE(3)   && .and. coll_no >=139
*set filter to p1_cd#0 .and. ((frem = space(4)) .or. (frem = "ATKT")) .and. res = space(3)      &&&&&.and. coll_no >=732 .AND. DUMMY=' '

set filter to p1_cd#0 .and. frem = space(4)  .and. res = space(3) .AND. RSLT $ 'PF'
go top
do while .not. eof()  &&&& .and.  sch = "E"
   SEQ      = 0
   TOT_CE   = 0
   TOT_GRGP = 0
   TOT_MAX  = 0
   TOT_OBT  = 0
   TOT_HASH = 0
   TOT_ORD  = 0
   TOT_CRED = 0
   *************** paper 1   ***************stp
           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->p1_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P1_T_42 > 0
              REPL ORD WITH A.P1_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P1_T_229 > 0
              REPL  HASH_MRK WITH A.P1_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P1_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P1_T+A.P1_T_EX
           REPL MARKS_REM WITH A.P1_T_RM
           REPL GR        WITH A.GTH1
           IF A.P1_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P1_I_42 > 0
               REPL  ORD WITH A.P1_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P1_I_229 > 0
               REPL HASH_MRK WITH A.P1_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P1_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P1_I
            REPL MARKS_REM WITH A.P1_I_RM
            REPL GR        WITH A.GIN1
            IF A.P1_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P1_T_42+A.P1_I_42+A.P1_44 > 0
               REPL ORD WITH (A.P1_I_42+A.P1_T_42+A.P1_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P1_I_229+A.P1_T_229) > 0
               REPL HASH_MRK WITH (A.P1_I_229+A.P1_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P1_I+A.P1_T+A.P1_T_EX)
             REPL GR        WITH A.GR1
             IF A.P1_T_RM='+' .AND. A.P1_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR1
             REPL GP WITH A.GP1
             REPL GRGP WITH A.CR1*A.GP1
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
***********END OF PAPER 1**********

***********START OF PAPER 2********   
           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com(A&F)Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->P2_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P2_T_42 > 0
              REPL ORD WITH A.P2_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P2_T_229 > 0
              REPL  HASH_MRK WITH A.P2_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P2_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P2_T+A.P2_T_EX
           REPL MARKS_REM WITH A.P2_T_RM
           REPL GR        WITH A.GTH2
           IF A.P2_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P2_I_42 > 0
               REPL  ORD WITH A.P2_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P2_I_229 > 0
               REPL HASH_MRK WITH A.P2_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P2_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P2_I
            REPL MARKS_REM WITH A.P2_I_RM
            REPL GR        WITH A.GIN2
            IF A.P2_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P2_T_42+A.P2_I_42+A.P2_44 > 0
               REPL ORD WITH (A.P2_I_42+A.P2_T_42+A.P2_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P2_I_229+A.P2_T_229) > 0
               REPL HASH_MRK WITH (A.P2_I_229+A.P2_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P2_I+A.P2_T+A.P2_T_EX)
             REPL GR        WITH A.GR2
             IF A.P2_T_RM='+' .AND. A.P2_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR2
             REPL GP WITH A.GP2
             REPL GRGP WITH A.CR2*A.GP2
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
************END OF PAPER 2*******************

************START OF PAPER 3*****************
           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com(A&F)Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->P3_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P3_T_42 > 0
              REPL ORD WITH A.P3_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P3_T_229 > 0
              REPL  HASH_MRK WITH A.P3_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P3_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P3_T+A.P3_T_EX
           REPL MARKS_REM WITH A.P3_T_RM
           REPL GR        WITH A.GTH3
           IF A.P3_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P3_I_42 > 0
               REPL  ORD WITH A.P3_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P3_I_229 > 0
               REPL HASH_MRK WITH A.P3_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P3_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P3_I
            REPL MARKS_REM WITH A.P3_I_RM
            REPL GR        WITH A.GIN3
            IF A.P3_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P3_T_42+A.P3_I_42+A.P3_44 > 0
               REPL ORD WITH (A.P3_I_42+A.P3_T_42+A.P3_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P3_I_229+A.P3_T_229) > 0
               REPL HASH_MRK WITH (A.P3_I_229+A.P3_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P3_I+A.P3_T+A.P3_T_EX)
             REPL GR        WITH A.GR3
             IF A.P3_T_RM='+' .AND. A.P3_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR3
             REPL GP WITH A.GP3
             REPL GRGP WITH A.CR3*A.GP3
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
**************END OF PAPER 3****************

**************START OF PAPER 4**************
           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com(A&F)Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->P4_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P4_T_42 > 0
              REPL ORD WITH A.P4_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P4_T_229 > 0
              REPL  HASH_MRK WITH A.P4_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P4_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P4_T+A.P4_T_EX
           REPL MARKS_REM WITH A.P4_T_RM
           REPL GR        WITH A.GTH4
           IF A.P4_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P4_I_42 > 0
               REPL  ORD WITH A.P4_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P4_I_229 > 0
               REPL HASH_MRK WITH A.P4_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P4_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P4_I
            REPL MARKS_REM WITH A.P4_I_RM
            REPL GR        WITH A.GIN4
            IF A.P4_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P4_T_42+A.P4_I_42+A.P4_44 > 0
               REPL ORD WITH (A.P4_I_42+A.P4_T_42+A.P4_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P4_I_229+A.P4_T_229) > 0
               REPL HASH_MRK WITH (A.P4_I_229+A.P4_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P4_I+A.P4_T+A.P4_T_EX)
             REPL GR        WITH A.GR1
             IF A.P4_T_RM='+' .AND. A.P4_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR4
             REPL GP WITH A.GP4
             REPL GRGP WITH A.CR4*A.GP4
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
*************END OF PAPER 4*******************

*************START OF PAPER 5*****************   
      
           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com(A&F)Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->P5_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P5_T_42 > 0
              REPL ORD WITH A.P5_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P5_T_229 > 0
              REPL  HASH_MRK WITH A.P5_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P5_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P5_T+A.P5_T_EX
           REPL MARKS_REM WITH A.P5_T_RM
           REPL GR        WITH A.GTH5
           IF A.P5_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P5_I_42 > 0
               REPL  ORD WITH A.P5_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P5_I_229 > 0
               REPL HASH_MRK WITH A.P5_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P5_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P5_I
            REPL MARKS_REM WITH A.P5_I_RM
            REPL GR        WITH A.GIN5
            IF A.P5_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P5_T_42+A.P5_I_42+A.P5_44 > 0
               REPL ORD WITH (A.P5_I_42+A.P5_T_42+A.P5_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P5_I_229+A.P5_T_229) > 0
               REPL HASH_MRK WITH (A.P5_I_229+A.P5_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P5_I+A.P5_T+A.P5_T_EX)
             REPL GR        WITH A.GR5
             IF A.P5_T_RM='+' .AND. A.P5_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR5
             REPL GP WITH A.GP5
             REPL GRGP WITH A.CR5*A.GP5
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
*************END OF PAPER 5**************

*************START OF PAPER 6************

           SELE 3
           APPE BLANK
           REPL COLL_NO WITH A.COLL_NO
           REPL SEAT_NO WITH A.SEAT_NO
           REPL PROG_NO WITH '3A00146'
           REPL SEM     WITH 'B.Com(A&F)Sem VI'
           REPL COURSE  WITH MEXAM
           REPL PERIOD  WITH MPER
           REPL PRN     WITH A.PRN
           REPL NAME      WITH A.NAME
           REPL SEX       WITH A.SEX
           sele 2
           loca for SUB_CD=a->P6_cd
           SELE 3
           REPL C_CODE WITH B.SUB_CD
           REPL C_NAME WITH B.SUB_NAME
           REPL HEAD   WITH 'THEORY'
           REPL MAX    WITH B.MAX_MARKS
           REPL MIN    WITH B.MIN_MARKS
           IF A.P6_T_42 > 0
              REPL ORD WITH A.P6_T_42
              REPL  AT_STAR WITH "@"
           ENDIF
           IF A.P6_T_229 > 0
              REPL  HASH_MRK WITH A.P6_T_229
              REPL HASH WITH "#"
           ENDIF
           IF A.P6_T_45 > 0
              REPL AT_STAR WITH "*"
           ENDIF
           REPL MARKS_OBT WITH A.P6_T+A.P6_T_EX
           REPL MARKS_REM WITH A.P6_T_RM
           REPL GR        WITH A.GTH6
           IF A.P6_T_RM='+'
              REPL GR_REM WITH "$"
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
           IF B.B_MAX > 0
              SELE 3
              APPEND BLANK
              REPL  COLL_NO   WITH A.COLL_NO
              REPL  SEAT_NO   WITH A.SEAT_NO
              REPL  PROG_NO   WITH '3A00146'
              REPL  SEM       WITH 'B.Com(A&F)Sem VI'
              REPL  COURSE    WITH MEXAM
              REPL  PERIOD    WITH MPER
              REPL  PRN       WITH A.PRN
              REPL  NAME      WITH A.NAME
              REPL  SEX       WITH A.SEX
              REPL C_CODE WITH B.SUB_CD
***              REPL C_NAME WITH B.SUB_NAME
              REPL HEAD   WITH 'INTERNAL'
              REPL MAX    WITH B.B_MAX
              REPL MIN    WITH B.B_MIN
            IF A.P6_I_42 > 0
               REPL  ORD WITH A.P6_I_42
               REPL AT_STAR WITH "@"
            ENDIF
            IF A.P6_I_229 > 0
               REPL HASH_MRK WITH A.P6_I_229
               REPL HASH WITH "#"
            ENDIF
            IF A.P6_I_45 > 0
               REPL AT_STAR WITH "*"
            ENDIF
            REPL MARKS_OBT WITH A.P6_I
            REPL MARKS_REM WITH A.P6_I_RM
            REPL GR        WITH A.GIN6
            IF A.P6_I_RM='+'
               REPL GR_REM WITH "$"
            ENDIF
            SEQ=SEQ+1
            REPL  PRINT_SEQ WITH SEQ
            *****TOTAL
            SELE 3
            APPEND BLANK
            REPL  COLL_NO   WITH A.COLL_NO
            REPL  SEAT_NO   WITH A.SEAT_NO
            REPL  PROG_NO   WITH '3A00146'
            REPL  SEM       WITH 'B.Com(A&F)Sem VI'
            REPL  COURSE    WITH MEXAM
            REPL  PERIOD    WITH MPER
            REPL  PRN       WITH A.PRN
            REPL  NAME      WITH A.NAME
            REPL  SEX       WITH A.SEX
            REPL C_CODE WITH B.SUB_CD
***            REPL C_NAME WITH B.SUB_NAME
            REPL HEAD   WITH 'TOTAL'
            REPL MAX    WITH 100
            IF A.P6_T_42+A.P6_I_42+A.P6_44 > 0
               REPL ORD WITH (A.P6_I_42+A.P6_T_42+A.P6_44)
               REPL AT_STAR WITH "@"
            ENDIF
            IF (A.P6_I_229+A.P6_T_229) > 0
               REPL HASH_MRK WITH (A.P6_I_229+A.P6_T_229)
               REPL HASH WITH "#"
             ENDIF
             REPL MARKS_OBT WITH (A.P6_I+A.P6_T+A.P6_T_EX)
             REPL GR        WITH A.GR1
             IF A.P6_T_RM='+' .AND. A.P6_I_RM = '+'
                REPL GR_REM WITH "$"
             ENDIF
             REPL CE WITH A.CR6
             REPL GP WITH A.GP6
             REPL GRGP WITH A.CR6*A.GP6
             SEQ=SEQ+1
             REPL  PRINT_SEQ WITH SEQ
             TOT_CE   = TOT_CE+CE
             TOT_GRGP = TOT_GRGP+GRGP
             TOT_MAX  = TOT_MAX+MAX
             TOT_OBT  = TOT_OBT+MARKS_OBT
             TOT_ORD  = TOT_ORD+ORD
             TOT_HASH = TOT_HASH+HASH_MRK
             TOT_CRED = TOT_CRED+CE
           ENDIF
*************END OF PAPER 6*******************      
      
*****    GRAND TOTAL LINE
           sele 3
           APPE BLANK
           REPL  COLL_NO   WITH A.COLL_NO
           REPL  SEAT_NO   WITH A.SEAT_NO
           REPL  PROG_NO   WITH '2C00146'
           REPL  SEM       WITH 'B.Com(A&F)Sem VI'
           REPL  COURSE    WITH MEXAM
           REPL  PERIOD    WITH MPER
           REPL  PRN       WITH A.PRN
           REPL  SEX       WITH A.SEX
           REPL  MAX       WITH TOT_MAX
           REPL  C_NAME    WITH 'GRAND TOTAL'
           IF TOT_ORD > 0  
              REPL ORD     WITH TOT_ORD
              REPL  AT_STAR WITH "@"
           endif
           ENDIF
           IF A.FLG_229='Y'
              REPL HASH_MRK WITH 10
              REPL HASH     WITH "#"
           ENDIF
           REPL MARKS_OBT WITH TOT_OBT
           REPL CE        WITH TOT_CE
           REPL CREDIT   WITH TOT_CRED
           IF A.RSLT $ 'DISP'
              REPL GRGP      WITH (TOT_GRGP)
           ELSE
              REPL GRGP      WITH 0
           ENDIF
           SEQ=SEQ+1
           REPL  PRINT_SEQ WITH SEQ
   sele 4
   APPE BLANK
   REPL  SEM       WITH 'B.Com(A&F)Sem VI'
   REPL  COURSE    WITH MEXAM
   REPL  PERIOD    WITH MPER
   REPL  PRN       WITH A.PRN
   REPL NAME      WITH A.NAME
   REPL  SEX       WITH A.SEX
   REPL  COLL_NO   WITH A.COLL_NO
   SELE 5
   LOCA FOR  COLL_NO = A.COLL_NO
   SELE 4
   REPL  COLL_NAME WITH E.S_NAME
   REPL  SEAT_NO   WITH A.SEAT_NO
   REPL   TCE         WITH TOT_CE
   REPL   GPA_RM      WITH ' '
   if a.rslt $ 'DISP'  
      REPL   REMARK      WITH 'SUCCESSFUL'
      REPL   GPA         WITH ALLTRIM(STR(TOT_GRGP))
   ENDIF
   if a.rslt = 'F'
      REPL   REMARK      WITH 'UNSUCCESSFUL'
      REPL   GPA         WITH '---'
   ENDIF
   REPL   RES         WITH A.RES
   REPL   FREM        WITH A.FREM
   REPL   SGPA_SEM1   WITH A.SEM1_GPI
   REPL   CR_SEM1     WITH A.SEM1_CR
   REPL   SGPA_SEM2   WITH A.SEM2_GPI
   REPL   CR_SEM2     WITH A.SEM2_CR
   REPL   SGPA_SEM3   WITH A.SEM2_GPI
   REPL   CR_SEM3     WITH A.SEM3_CR
   REPL   SGPA_SEM4   WITH A.SEM4_GPI
   REPL   CR_SEM4     WITH A.SEM4_CR
   REPL   SGPA_SEM5   WITH A.SEM5_GPI
   REPL   CR_SEM5     WITH A.SEM5_CR
   REPL   SGPA_SEM6   WITH A.TOTGPA
   REPL   CR_SEM6     WITH A.SEM6_CR
   REPL   CGPA        WITH A.CGPI
   IF A.TOT_229 > 0
      REPL   TOT_229     WITH '#'+TRANS(A.TOT_229/100,'9.99')
   ENDIF
   IF A.CLS_43 >0
      REPL   GCGPA       WITH '@'+TRANS(A.CLS_43,'9.99')
   ENDIF
**
**   REPL   OUT1        WITH A.OUTOF1
**   REPL   OBT1        WITH A.MARKS1
**   REPL   OUT2        WITH A.OUTOF2
**   REPL   OBT2        WITH A.MARKS2
**   REPL   OUT3        WITH A.OUTOF3
**   REPL   OBT3        WITH A.MARKS3
**   REPL   OUT4        WITH A.OUTOF4
**   REPL   OBT4        WITH A.MARKS4
**   REPL   OUT5        WITH A.OUTOF5
**   REPL   OBT5        WITH A.MARKS5
**   REPL   OUT6        WITH A.OUTOF6
**   REPL   OBT6        WITH A.MARKS6
**   REPL   PERCENTAGE  WITH A.PERCENT
**   
   REPL   RSLT_DATE   WITH MDATE
   *
   SELE 1
   skip
enddo
sele 4
inde on seat_no to u
sele 6
use photofile
inde on seat_no to p
sele 4
set relation to seat_no into f
set filt to d.seat_no = f.seat_no
go top
repl all d.photo_path with f.photo
close all
clear all
clear
