
****************************************************************
****************** PROGRAM FOR OR-CALCULATION ******************
*********** B.Sc.(I.T.)(CHOICE BAESD) 1ST HALF,2019 ************
****************************************************************

clea
clos all
set devi to scre
set talk off
set echo off
set step off
CLOS ALL

DO WHILE .T.

public O5042,O50421,O50422,O50423,O50424,O50425,O50426,O50427,O50428,O50429,O504210,O504211,O504212,O504213,O504214,O504215,O504216,O504217,O504218,O504219,O504220,O504221,O504222,O504223
public O229,O2291,O2292,O2293,O2294,O2295,O2296,O2297,O2298,O2299,O22910,O22911,O22912,O22913,O22914,O22915,O22916,O22917,O22918,O22919,O22920,O22921,O22922,O22923
public SD1,SD2,SD3,SD4,SD5,SD6,SD7,SD8,SD9,SD10,SD11,SD12,SD13,SD14,SD15,SD16,SD17,SD18,SD19,SD20,SD21,SD22,SD23
public OR1,OR2,OR3,OR4,OR5,OR6,OR7,OR8,OR9,OR10,OR11,OR12,OR13,OR14,OR15,OR16,OR17,OR18,OR19,OR20,OR21,OR22,OR23
public O91,O92,O93,O94,O95,O96,O97,O98,O99,O910,O911,O912,O913,O914,O915,O916,O917,O918,O919,O920,O921,O922,O923
public r1,r2,r3,r4,r5,r6,r7,r8,r9,r10,r11,r12,r13,r14,r15,r16,r17,r18,r19,r20,r21,r22,r23
PUBLIC FAILSD,mcarr,SUMGPT,SUMCET,SGPI
PRIV TOTHEAD,MAX
TOTHEAD=0
MAX = 0
examm='BS6'

store  space(1) to M_RESULT
store  0 TO mseat,FAILSD,SUB_CNT
tcls=.f.
   
   clea
   
   set devi to scre
   @4,2 say "ENTER EXAM NAME (e.g. BS6) :"get examm pict '@!'
   @6,2 say "ENTER SEAT NO. (0. FOR ALL) :"get MSEAT PICT '9999999'
   READ
   if readkey()= 12. .or. readkey()= 268
      exit
   endif

   MM=EXAMM+'MRK.DBF'

   sele 1
   use &mm
   index on seat_NO to S
      
   SELE 2
   USE BS6SUB
   INDE ON SUB_CD TO SUB

   SELE 1
*****   SET FILT TO RP='1'
**   SET FILT TO DUM11 = 'Q'
**   SET FILT TO SEAT_NO = 4066602   &&&&.OR. SEAT_NO = 4066612
**SET FILT TO DUMMY='X'
   GO TOP
   BROW

   do while  !eof()
     IF MSEAT > 0
       SEEK MSEAT
     ENDIF      

     do case
        CASE  examm='BS6'

             STORE 150 TO MAX11
             STORE  60 TO MIN11

             STORE  75 TO MAX1,MAX3,MAX5,MAX7,MAX9
             STORE  30 TO MIN1,MIN3,MIN5,MIN7,MIN9

             STORE  25 TO MAX2,MAX4,MAX6,MAX8,MAX10
             STORE  10 TO MIN2,MIN4,MIN6,MIN8,MIN10

             STORE  50 TO MAX12,MAX13,MAX14,MAX15
             STORE  20 TO MIN12,MIN13,MIN14,MIN15


             STORE ' ' TO SD1,SD2,SD3,SD4,SD5,SD6,SD7,SD8,SD9,SD10,SD11,SD12,SD13,SD14,SD15,SD16,SD17,SD18,SD19,SD20
             STORE ' ' TO R1,R2,R3,R4,R5,R6,R7,R8,R9,R10,R11,R12,R13,R14,R15,R16,R17,R18,R19,R20
             STORE ' ' TO OR1,OR2,OR3,OR4,OR5,OR6,OR7,OR8,OR9,OR10,OR11,OR12,OR13,OR14,OR15,OR16,OR17,OR18,OR19,OR20
             STORE ' ' TO O91,O92,O93,O94,O95,O96,O97,O98,O99,O910,O911,O912,O913,O914,O915,O916,O917,O918,O919,O920

**             STORE 0 TO RL1,RL2,RL3,RL4,RL5,RL6,RL7,RL8,RL9,RL10,RL11,RL12,RL13,RL14,RL15,RL16,RL17,RL18,RL19,RL20
             STORE 0 TO O5042,O50421,O50422,O50423,O50424,O50425,O50426,O50427,O50428,O50429,O504210,O504211
             STORE 0 TO O504212,O504213,O504214,O504215,O504216,O504217,O504218,O504219,O504220
             STORE 0 TO O229,O2291,O2292,O2293,O2294,O2295,O2296,O2297,O2298,O2299,O22910,O22911
             STORE 0 TO O22912,O22913,O22914,O22915,O22916,O22917,O22918,O22919,O22920

             SD1='P1_T+P1_T_EX+O50421+O2291'
             SD2='P1_I+O50422+O2292'
                      
             SD3='P2_T+P2_T_EX+O50423+O2293'
             SD4='P2_I+O50424+O2294'
                      
             SD5='P3_T+P3_T_EX+O50425+O2295'
             SD6='P3_I+O50426+O2296'
                      
             SD7='P4_T+P4_T_EX+O50427+O2297'
             SD8='P4_I+O50428+O2298'
                      
             SD9='P5_T+P5_T_EX+O50429+O2299'
             SD10='P5_I+O504210+O22910'

             SD11='P6_P+O504211+O22911'
             SD12='P7_P+O504212+O22912'
             SD13='P8_P+O504213+O22913'
             SD14='P9_P+O504214+O22914'
             SD15='P10_P+O504215+O22915'
***
             PSD1='P1_T+P1_T_EX'
             PSD2='P1_I'
                      
             PSD3='P2_T+P2_T_EX'
             PSD4='P2_I'
                      
             PSD5='P3_T+P3_T_EX'
             PSD6='P3_I'
                      
             PSD7='P4_T+P4_T_EX'
             PSD8='P4_I'
                      
             PSD9='P5_T+P5_T_EX'
             PSD10='P5_I'

             PSD11='P6_P'
             PSD12='P7_P'
             PSD13='P8_P'
             PSD14='P9_P'
             PSD15='P10_P'
***

             OR1='P1_T_42'
             OR2='P1_I_42'

             OR3='P2_T_42'
             OR4='P2_I_42'
                      
             OR5='P3_T_42'
             OR6='P3_I_42'

             OR7='P4_T_42'
             OR8='P4_I_42'
                      
             OR9='P5_T_42'
             OR10='P5_I_42'

             OR11='P6_P_42'
             OR12='P7_P_42'
             OR13='P8_P_42'
             OR14='P9_P_42'
             OR15='P10_P_42'


             O91='P1_T_229'
             O92='P1_I_229'
                      
             O93='P2_T_229'
             O94='P2_I_229'
                      
             O95='P3_T_229'
             O96='P3_I_229'
                      
             O97='P4_T_229'
             O98='P4_I_229'
                      
             O99='P5_T_229'
             O910='P5_I_229'
                      
             O911='P6_P_229'
             O912='P7_P_229'
             O913='P8_P_229'
             O914='P9_P_229'
             O915='P10_P_229'


             R1='P1_T_RM'
             R2='P1_I_RM'
                      
             R3='P2_T_RM'
             R4='P2_I_RM'
                      
             R5='P3_T_RM'
             R6='P3_I_RM'
                      
             R7='P4_T_RM'
             R8='P4_I_RM'
                      
             R9='P5_T_RM'
             R10='P5_I_RM'
                      
             R11='P6_P_RM'
             R12='P7_P_RM'
             R13='P8_P_RM'
             R14='P9_P_RM'
             R15='P10_P_RM'

        otherwise
             wait "Case has to be added for this branch" 

     endcase


 DO INIT

****  ABSENT CONDITION
do case
  CASE  examm='BS6'

	IF    P1_T_RM$'+A' .AND. P2_T_RM$'+A' .AND. P3_T_RM$'+A' .AND. P4_T_RM$'+A' .AND. P5_T_RM$'+A';
	.AND. P1_I_RM$'+A' .AND. P2_I_RM$'+A' .AND. P3_I_RM$'+A' .AND. P4_I_RM$'+A' .AND. P5_I_RM$'+A';
    .AND. P6_P_RM$'+A' .AND. P7_P_RM$'+A' .AND. P8_P_RM$'+A' .AND. P9_P_RM$'+A' .AND. P10_P_RM$'+A'
		REPL RSLT WITH 'A'
		REPL FREM WITH 'ABS'
		DO GRADE_CAL
		SKIP
		LOOP
	ENDIF

  otherwise
       wait "Case has to be added for this branch" 
endcase

****

 mcarr=' '
 if p1_t_rm='+'.or.p2_t_rm='+'.or.p3_t_rm='+'.or.p4_t_rm='+'.or. p5_t_rm='+';
   .or. p1_i_rm='+'.or.p2_i_rm='+'.or.p3_i_rm='+'.or.p4_i_rm='+'.or. p5_i_rm='+';
   .or. p6_p_rm='+'.or. p7_p_rm='+'.or. p8_p_rm='+'.or. p9_p_rm='+'.or. p10_p_rm='+'
      mcarr='Y'
 endif  

**   DO INIT
**   DO NEW_RULE
   DO CHECKC1

** SET TALK ON
** SET STEP ON

**   IF MCARR=' '
	 IF A.FLG_229='Y' .AND. MCARR=' '
	   DO FST_229
	 ENDIF
     DO O5042
     DO CHECKC1
     CFLG=.F.

     IF FAILSD > 0
       STORE 0 TO O5042,O50421,O50422,O50423,O50424,O50425,O50426,O50427,O50428,O50429,O504210,O504211
       STORE 0 TO O504212,O504213,O504214,O504215,O504216,O504217,O504218,O504219,O504220
       DO CHECKC1

       IF FAILSD=1 .AND. MCARR=' '
		 DO O5045
		 CFLG=.T.
		 DO CHECKC1
		 IF FAILSD > 0
			STORE 0 TO O5042,O50421,O50422,O50423,O50424,O50425,O50426,O50427,O50428,O50429,O504210,O504211
			STORE 0 TO O504212,O504213,O504214,O504215,O504216,O504217,O504218,O504219,O504220
			CFLG=.F.
		 ENDIF
       ENDIF
       DO RESULT1
     ELSE
       DO RESULT1
     ENDIF             
**   ELSE
**     DO RESULT1
**   ENDIF

   if OR1#' '
      repl &OR1 with O50421
   endif
   if OR2#' '
      repl &OR2 with O50422
   endif
   if OR3#' '
      repl &OR3 with O50423
   endif
   if OR4#' '
      repl &OR4 with O50424
   endif
   if OR5#' '
      repl &OR5 with O50425
   endif
   if OR6#' '
      repl &OR6 with O50426
   endif
   if OR7#' '
      repl &OR7 with O50427
   endif
   if OR8#' '
      repl &OR8 with O50428
   endif
   if OR9#' '
      repl &OR9 with O50429
   endif
   if OR10#' '
      repl &OR10 with O504210
   endif
   if OR11#' '
      repl &OR11 with O504211
   endif
   if OR12#' '
      repl &OR12 with O504212
   endif
   if OR13#' '
      repl &OR13 with O504213
   endif
   if OR14#' '
      repl &OR14 with O504214
   endif
   if OR15#' '
      repl &OR15 with O504215
   endif
   if OR16#' '
      repl &OR16 with O504216
   endif
   if OR17#' '
      repl &OR17 with O504217
   endif
   if OR18#' '
      repl &OR18 with O504218
   endif
   if OR19#' '
      repl &OR19 with O504219
   endif
   if OR20#' '
      repl &OR20 with O504220
   endif

   repl RSLT with m_RESULT
**   SET STEP ON
**   SET TALK ON
   IF FLG_229 = 'Y' .AND. RSLT='F' .AND. MCARR=' '
      DO O_229
      DO RESULT1
   ENDIF

**   DO O5044A
   DO GRADE_CAL

   SELE 1
   IF RSLT = 'P'
     SGPI = ROUND(SUMGPT/sumcet,2)
   ENDIF
   REPL TOTCG WITH SUMGPT
   REPL TOTGPA WITH SGPI
**   IF FLG_229 = 'Y'
**	 SG229 = 10 - (P1_T_229+P1_I_229+P2_T_229+P2_I_229+P3_T_229+P3_I_229+P4_T_229+P4_I_229;
**			  +P5_T_229+P5_I_229+P6_P_229+P7_P_229+P8_P_229+P9_P_229+P10_P_229)
**
**	 IF SG229 > 0
**	   SGPI = ROUND(SGPI+(TOT_229/100),2)
**	 ENDIF
**   ENDIF

   IF RSLT='P' .AND. (SEM1_GPI=0 .OR. SEM2_GPI=0 .OR. SEM3_GPI=0 .OR. SEM4_GPI=0 .OR. SEM5_GPI=0)
      REPL RES WITH 'RLE'
   ENDIF

************** CGPI and Final Grade Calculation
STORE 0  TO cumGPI
STORE 0  TO TOT_CR

**SET TALK ON
**SET STEP ON

IF RSLT = 'P' .AND. RES = ' ' .AND. FREM = ' '

*********** FOR CGPI = ä(CG)/ä(C) ********************************************************************
**	TOT_CR = SEM1_CRED + SEM2_CRED + SEM3_CRED + SEM4_CRED + SEM5_CRED + SUMCET
**	cumGPI = ((SEM1_GPI*SEM1_CRED)+(SEM2_GPI*SEM2_CRED)+(SEM3_GPI*SEM3_CRED)+(SEM4_GPI*SEM4_CRED);
**			+(SEM5_GPI*SEM5_CRED)+SUMGPT) / TOT_CR

********************* FOR CGPI = ä(SGPI)/6 *********************
  cumGPI = ROUND(((SEM1_GPI + SEM2_GPI + SEM3_GPI + SEM4_GPI + SEM5_GPI + SGPI+(TOT_229/100))/6),2)

   REPL CGPI WITH cumGPI
   DO O5043
   
   IF GCGPI_O43 = 0
      DO O5044A
      IF FLG5044 = 'Y'
         DO GRADE_CAL
         REPL TOTCG WITH SUMGPT
         IF RSLT = 'P'
            SGPI = ROUND(SUMGPT/sumcet,2)
         ENDIF
         REPL TOTGPA WITH SGPI
         cumGPI = ROUND(((SEM1_GPI + SEM2_GPI + SEM3_GPI + SEM4_GPI + SEM5_GPI + SGPI+(TOT_229/100))/6),2)
         REPL CGPI WITH cumGPI
      ENDIF
   ENDIF
ENDIF
skip
enddo   &&& end main database loop

EXIT
ENDDO  ** end MAIN LOOP



*************
PROC INIT

if p1_t_rm$('EF')
   repl p1_t_rm with ' '
endif

if p2_t_rm$('EF')
   repl p2_t_rm with ' '
endif

if p3_t_rm$('EF')
   repl p3_t_rm with ' '
endif

if p4_t_rm$('EF')
   repl p4_t_rm with ' '
endif

if p5_t_rm$('EF')
   repl p5_t_rm with ' '
endif

****** Internal *********
if p1_i_rm$('EF')
   repl p1_i_rm with ' '
endif

if p2_i_rm$('EF')
   repl p2_i_rm with ' '
endif

if p3_i_rm$('EF')
   repl p3_i_rm with ' '
endif

if p4_i_rm$('EF')
   repl p4_i_rm with ' '
endif

if p5_i_rm$('EF')
   repl p5_i_rm with ' '
endif


****** Practical *********
if p6_p_rm$('EF')
   repl p6_p_rm with ' '
endif

if p7_p_rm$('EF')
   repl p7_p_rm with ' '
endif

if p8_p_rm$('EF')
   repl p8_p_rm with ' '
endif

if p9_p_rm$('EF')
   repl p9_p_rm with ' '
endif

if p10_p_rm$('EF')
   repl p10_p_rm with ' '
endif

******* O.5042 ********
repl p1_t_42 with 0
repl p2_t_42 with 0
repl p3_t_42 with 0
repl p4_t_42 with 0
repl p5_t_42 with 0
*
repl p1_i_42 with 0
repl p2_i_42 with 0
repl p3_i_42 with 0
repl p4_i_42 with 0
repl p5_i_42 with 0
*
repl p6_p_42 with 0
repl p7_p_42 with 0
repl p8_p_42 with 0
repl p9_p_42 with 0
repl p10_p_42 with 0

******* O.5045 ********
repl p1_t_45 with 0
repl p2_t_45 with 0
repl p3_t_45 with 0
repl p4_t_45 with 0
repl p5_t_45 with 0
*
repl p1_i_45 with 0
repl p2_i_45 with 0
repl p3_i_45 with 0
repl p4_i_45 with 0
repl p5_i_45 with 0
*
repl p6_p_45 with 0
repl p7_p_45 with 0
repl p8_p_45 with 0
repl p9_p_45 with 0
repl p10_p_45 with 0

******* O.229 ********
repl p1_t_229 with 0
repl p2_t_229 with 0
repl p3_t_229 with 0
repl p4_t_229 with 0
repl p5_t_229 with 0
*
repl p1_i_229 with 0
repl p2_i_229 with 0
repl p3_i_229 with 0
repl p4_i_229 with 0
repl p5_i_229 with 0
*
repl p6_p_229 with 0
repl p7_p_229 with 0
repl p8_p_229 with 0
repl p9_p_229 with 0
repl p10_p_229 with 0

***********************
repl frem with '    '
repl res  with '   '
repl rslt with ' '
repl flg5044 with ' '
**repl totgrade with ' '
repl tot_229 with 0
repl totcg with 0
repl totgpa with 0
repl cgpi with 0
repl gcgpi_o43 with 0

RETURN



******************
proc NEW_RULE

i=1
do putmax

do while i<=TOTHEAD
  RL=0

  do case
	case i=1
      min = min1
      SD = &SD1
	case i=2
      min = min2
      SD = &SD2
      LD = &SD1
	case i=3
      min = min3
      SD = &SD3
      LD = &SD2
	case i=4
      min = min4
      SD = &SD4
      LD = &SD3
	case i=5
      min = min5
      SD = &SD5
      LD = &SD4
	case i=6
      min = min6
      SD = &SD6
      LD = &SD5
	case i=7
      min = min7
      SD = &SD7
      LD = &SD6
	case i=8
      min = min8
      SD = &SD8
      LD = &SD7
	case i=9
      min = min9
      SD = &SD9
      LD = &SD8
	case i=10
      min = min10
      SD = &SD10
      LD = &SD9
	case i=11
      min = min11
      SD = &SD11
      LD = &SD10
	case i=12
      min = min12
      SD = &SD12
      LD = &SD11
	case i=13
      min = min13
      SD = &SD13
      LD = &SD12
	case i=14
      min = min14
      SD = &SD14
      LD = &SD13
	case i=15
      min = min15
      SD = &SD15
      LD = &SD14
	case i=16
      min = min16
      SD = &SD16
      LD = &SD15
	case i=17
      min = min17
      SD = &SD17
      LD = &SD16
	case i=18
      min = min18
      SD = &SD18
      LD = &SD17
	case i=19
      min = min19
      SD = &SD19
      LD = &SD18
	case i=20
      min = min20
      SD = &SD20
      LD = &SD19
	case i=21
      min = min21
      SD = &SD21
      LD = &SD20
	case i=22
      min = min22
      SD = &SD22
      LD = &SD21
	case i=23
      min = min23
      SD = &SD23
      LD = &SD22
  endcase

  if min = 8
    If SD < min
      IF LD+SD >= 50
        RL = min-SD
      ENDIF
    Endif
  endif

  do case
	case i=1
      RL1 = RL

	case i=2
      RL2 = RL

	case i=3
      RL3 = RL

	case i=4
      RL4 = RL

	case i=5
      RL5 = RL

	case i=6
      RL6 = RL

	case i=7
      RL7 = RL

	case i=8
      RL8 = RL

	case i=9
      RL9 = RL

	case i=10
      RL10 = RL

	case i=11
      RL11 = RL

	case i=12
      RL12 = RL

	case i=13
      RL13 = RL

	case i=14
      RL14 = RL

	case i=15
      RL15 = RL

	case i=16
      RL16 = RL

	case i=17
      RL17 = RL

	case i=18
      RL18 = RL

	case i=19
      RL19 = RL

	case i=20
      RL20 = RL

	case i=21
      RL21 = RL

	case i=22
      RL22 = RL

	case i=23
      RL23 = RL

  endcase
  i=i+1
enddo
return




************ORD O.5042
proc o5042

i=1
do putmax

do while i<=TOTHEAD
  O5042=0
  do case
	case i=1
      maxa = CAL5042(max1)
      min = min1
      SD = &SD1
	case i=2
      maxa = CAL5042(max2)
      min = min2
      SD = &SD2
	case i=3
      maxa = CAL5042(max3)
       min = min3
      SD = &SD3
	case i=4
      maxa = CAL5042(max4)
      min = min4
      SD = &SD4
	case i=5
      maxa = CAL5042(max5)
      min = min5
      SD = &SD5
	case i=6
      maxa = CAL5042(max6)
      min = min6
      SD = &SD6
	case i=7
      maxa = CAL5042(max7)
      min = min7
      SD = &SD7
	case i=8
      maxa = CAL5042(max8)
      min = min8
      SD = &SD8
	case i=9
      maxa = CAL5042(max9)
      min = min9
      SD = &SD9
	case i=10
      maxa = CAL5042(max10)
      min = min10
      SD = &SD10
	case i=11
      maxa = CAL5042(max11)
      min = min11
      SD = &SD11
	case i=12
      maxa = CAL5042(max12)
      min = min12
      SD = &SD12
	case i=13
      maxa = CAL5042(max13)
      min = min13
      SD = &SD13
	case i=14
      maxa = CAL5042(max14)
      min = min14
      SD = &SD14
	case i=15
      maxa = CAL5042(max15)
      min = min15
      SD = &SD15
	case i=16
      maxa = CAL5042(max16)
      min = min16
      SD = &SD16
	case i=17
      maxa = CAL5042(max17)
      min = min17
      SD = &SD17
	case i=18
      maxa = CAL5042(max18)
      min = min18
      SD = &SD18
	case i=19
      maxa = CAL5042(max19)
      min = min19
      SD = &SD19
	case i=20
      maxa = CAL5042(max20)
      min = min20
      SD = &SD20
  endcase

  if SD < min
     store min-SD to O5042
     if O5042 > maxa
        O5042 = maxa
     endif
  endif

  if O5042>max
     O5042=max
  endif

  do case
	case i=1
      O50421 = O5042

	case i=2
      O50422 = O5042

	case i=3
      O50423 = O5042

	case i=4
      O50424 = O5042

	case i=5
      O50425 = O5042

	case i=6
      O50426 = O5042

	case i=7
      O50427 = O5042

	case i=8
      O50428 = O5042

	case i=9
      O50429 = O5042

	case i=10
      O504210 = O5042

	case i=11
      O504211 = O5042

	case i=12
      O504212 = O5042

	case i=13
      O504213 = O5042

	case i=14
      O504214 = O5042

	case i=15
      O504215 = O5042

	case i=16
      O504216 = O5042

	case i=17
      O504217 = O5042

	case i=18
      O504218 = O5042

	case i=19
      O504219 = O5042

	case i=20
      O504220 = O5042

  endcase
  max = max-O5042
  if max <= 0
     exit
  endif
  i=i+1
enddo
return


****************
proc CHECKC
failSd=0
i=1
do putmax

do while i <= TOTHEAD
 do case
   case i=1
      min = min1
      SD = &SD1
   case i=2
      min = min2
      SD = &SD2
   case i=3
      min = min3
      SD = &SD3
   case i=4
      min = min4
      SD = &SD4
   case i=5
      min = min5
      SD = &SD5
   case i=6
      min = min6
      SD = &SD6
   case i=7
      min = min7
      SD = &SD7
   case i=8
      min = min8
      SD = &SD8
   case i=9
      min = min9
      SD = &SD9
   case i=10
      min = min10
      SD = &SD10
   case i=11
      min = min11
      SD = &SD11
   case i=12
      min = min12
      SD = &SD12
   case i=13
      min = min13
      SD = &SD13
   case i=14
      min = min14
      SD = &SD14
   case i=15
      min = min15
      SD = &SD15
   case i=16
      min = min16
      SD = &SD16
   case i=17
      min = min17
      SD = &SD17
   case i=18
      min = min18
      SD = &SD18
   case i=19
      min = min19
      SD = &SD19
   case i=20
      min = min20
      SD = &SD20
 endcase

  if i<=9
     r='r'+str(i,1)
  else
     r='r'+str(i,2)
  endif  
   
  if SD < min  .or. &r = 'A'
     failSD = failSD + 1
  endif
  i=i+1
enddo
retu



***********
proc CHECKC1
failSd=0
i=1
do putmax

do while i <= TOTHEAD
 do case
   case i=1
      min = min1
      SD = &SD1
   case i=2
      min = min2
      SD = &SD2
      IF min = 8
        LD = &SD1-O50422
      ENDIF
   case i=3
      min = min3
      SD = &SD3
      IF min = 8
        LD = &SD2-O50423
      ENDIF
   case i=4
      min = min4
      SD = &SD4
      IF min = 8
        LD = &SD3-O50424
      ENDIF
   case i=5
      min = min5
      SD = &SD5
      IF min = 8
        LD = &SD4-O50425
      ENDIF
   case i=6
      min = min6
      SD = &SD6
      IF min = 8
        LD = &SD5-O50426
      ENDIF
   case i=7
      min = min7
      SD = &SD7
      IF min = 8
        LD = &SD6-O50427
      ENDIF
   case i=8
      min = min8
      SD = &SD8
      IF min = 8
        LD = &SD7-O50428
      ENDIF
   case i=9
      min = min9
      SD = &SD9
      IF min = 8
        LD = &SD8-O50429
      ENDIF
   case i=10
      min = min10
      SD = &SD10
      IF min = 8
        LD = &SD9-O504210
      ENDIF
   case i=11
      min = min11
      SD = &SD11
      IF min = 8
        LD = &SD10-O504211
      ENDIF
   case i=12
      min = min12
      SD = &SD12
      IF min = 8
        LD = &SD11-O504212
      ENDIF
   case i=13
      min = min13
      SD = &SD13
      IF min = 8
        LD = &SD12-O504213
      ENDIF
   case i=14
      min = min14
      SD = &SD14
      IF min = 8
        LD = &SD13-O504214
      ENDIF
   case i=15
      min = min15
      SD = &SD15
      IF min = 8
        LD = &SD14-O504215
      ENDIF
   case i=16
      min = min16
      SD = &SD16
      IF min = 8
        LD = &SD15-O504216
      ENDIF
   case i=17
      min = min17
      SD = &SD17
      IF min = 8
        LD = &SD16-O504217
      ENDIF
   case i=18
      min = min18
      SD = &SD18
      IF min = 8
        LD = &SD17-O504218
      ENDIF
   case i=19
      min = min19
      SD = &SD19
      IF min = 8
        LD = &SD18-O504219
      ENDIF
   case i=20
      min = min20
      SD = &SD20
      IF min = 8
        LD = &SD19-O504220
      ENDIF
 endcase

  if i<=9
     r='r'+str(i,1)
  else
     r='r'+str(i,2)
  endif  
   
  if &r = 'A'
     failSD = failSD + 1
  else
     if SD < min
	   if min = 8
	     if LD+SD < 50
	       failSD = failSD + 1
	     else
	       o42 = 'o5042' + alltrim(str(i))
	       store 0 to &o42
	     endif
	   else
	     failSD = failSD + 1
	   endif
	 endif
   endif
   i=i+1
enddo
retu



***********
proc o5045
i=1

do case

    CASE  examm='BS6'

         OR1='P1_T_45'
         OR2='P1_I_45'
         
         OR3='P2_T_45'
         OR4='P2_I_45'
         
         OR5='P3_T_45'
         OR6='P3_I_45'
         
         OR7='P4_T_45'
         OR8='P4_I_45'
                      
         OR9='P5_T_45'
         OR10='P5_I_45'
         
         OR11='P6_P_45'
         OR12='P7_P_45'
         OR13='P8_P_45'
         OR14='P9_P_45'
         OR15='P10_P_45'

    otherwise
         wait "Case has to be added for this branch" 

endcase

** SET TALK ON
** SET STEP ON

do while i <= TOTHEAD
  do putmax
  O5042=0
  do case
    case i=1
      maxa= max
      min = min1
      SD = &SD1
      max = ROUND(0.10*max1,0)

    case i=2
      maxa=max
      min = min2
      SD=&SD2
      max=ROUND(0.10*max2,0)

    case i=3
      maxa=max
      min = min3
      SD=&SD3
      max=ROUND(0.10*max3,0)

    case i=4
      maxa=max
      min = min4
      SD=&SD4
      max=ROUND(0.10*max4,0)

    case i=5
      maxa=max
      min = min5
      SD=&SD5
      max=ROUND(0.10*max5,0)

    case i=6
      maxa=max
      min = min6
      SD=&SD6
      max=ROUND(0.10*max6,0)

    case i=7
      maxa=max
      min = min7
      SD=&SD7
      max=ROUND(0.10*max7,0)

    case i=8
      maxa=max
      min = min8
      SD=&SD8
      max=ROUND(0.10*max8,0)

    case i=9
      maxa=max
      min = min9
      SD=&SD9
      max=ROUND(0.10*max9,0)

    case i=10
      maxa=max
      min = min10
      SD=&SD10
      max=ROUND(0.10*max10,0)

    case i=11
      maxa=max
      min = min11
      SD=&SD11
      max=ROUND(0.10*max11,0)

    case i=12
      maxa=max
      min = min12
      SD=&SD12
      max=ROUND(0.10*max12,0)

    case i=13
      maxa=max
      min = min13
      SD=&SD13
      max=ROUND(0.10*max13,0)

    case i=14
      maxa=max
      min = min14
      SD=&SD14
      max=ROUND(0.10*max14,0)

    case i=15
      maxa=max
      min = min15
      SD=&SD15
      max=ROUND(0.10*max15,0)

    case i=16
      maxa=max
      min = min16
      SD=&SD16
      max=ROUND(0.10*max16,0)

    case i=17
      maxa=max
      min = min17
      SD=&SD17
      max=ROUND(0.10*max17,0)

    case i=18
      maxa=max
      min = min18
      SD=&SD18
      max=ROUND(0.10*max18,0)

    case i=19
      maxa=max
      min = min19
      SD=&SD19
      max=ROUND(0.10*max19,0)

    case i=20
      maxa=max
      min = min20
      SD=&SD20
      max=ROUND(0.10*max20,0)

  endcase
   
   if maxa > MAX   &&& MINIMUM MARKS WILL BE GIVEN
      maxa = MAX
   endif
   
   if SD < min
      store min-SD to O5042
      if O5042 > maxa
         O5042 = maxa
      endif
   endif

   if O5042 > max
      O5042 = max
   endif

  do case
	case i=1
      O50421 = O5042

	case i=2
      O50422 = O5042

	case i=3
      O50423 = O5042

	case i=4
      O50424 = O5042

	case i=5
      O50425 = O5042

	case i=6
      O50426 = O5042

	case i=7
      O50427 = O5042

	case i=8
      O50428 = O5042

	case i=9
      O50429 = O5042

	case i=10
      O504210 = O5042

	case i=11
      O504211 = O5042

	case i=12
      O504212 = O5042

	case i=13
      O504213 = O5042

	case i=14
      O504214 = O5042

	case i=15
      O504215 = O5042

	case i=16
      O504216 = O5042

	case i=17
      O504217 = O5042

	case i=18
      O504218 = O5042

	case i=19
      O504219 = O5042

	case i=20
      O504220 = O5042

  endcase
   
  max=max-O5042
  
  if O5042 > 0
    exit
  endif
        
  if max <= 0
     exit
  endif
   
  i=i+1

enddo
return


*********************
PROC O5044A
  Org = p1_t_42+p2_t_42+p3_t_42+p4_t_42+p5_t_42+p1_I_42+p2_I_42+p3_I_42+p4_I_42+p5_I_42;
       +p6_P_42+p7_P_42+p8_P_42+p9_P_42+p10_P_42;
       +p1_t_45+p2_t_45+p3_t_45+p4_t_45+p5_t_45+p1_I_45+p2_I_45+p3_I_45+p4_I_45+p5_I_45;
       +p6_P_45+p7_P_45+p8_P_45+p9_P_45+p10_P_45
***       +p1_t_229+p2_t_229+p3_t_229+p4_t_229+p5_t_229+p1_I_229+p2_I_229+p3_I_229+p4_I_229+p5_I_229;
***       +p6_P_229+p7_P_229+p8_P_229+p9_P_229+p10_P_229+TOT_229 

****** APPLICABLE TO FRESH STUDENTS ONLY
 IF ORG=0 .AND. RSLT="P" .AND. MCARR=' ' &&&.AND. REX=1
   IF SUB_CNT < 2  .AND. (P1_T+P1_T_EX+P1_I+P1_T_229+P1_I_229>=77 .AND. P1_T+P1_T_EX+P1_I+P1_T_229+P1_I_229<80) 
      REPL P1_T_42 WITH (80 - (P1_T+P1_T_EX+P1_I+P1_T_229+P1_I_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P2_T+P2_T_EX+P2_I+P2_T_229+P2_I_229>=77 .AND. P2_T+P2_T_EX+P2_I+P2_T_229+P2_I_229<80) 
      REPL P2_T_42 WITH (80 - (P2_T+P2_T_EX+P2_I+P2_T_229+P2_I_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P3_T+P3_T_EX+P3_I+P3_T_229+P3_I_229>=77 .AND. P3_T+P3_T_EX+P3_I+P3_T_229+P3_I_229<80) 
      REPL P3_T_42 WITH (80 - (P3_T+P3_T_EX+P3_I+P3_T_229+P3_I_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P4_T+P4_T_EX+P4_I+P4_T_229+P4_I_229>=77 .AND. P4_T+P4_T_EX+P4_I+P4_T_229+P4_I_229<80) 
      REPL P4_T_42 WITH (80 - (P4_T+P4_T_EX+P4_I+P4_T_229+P4_I_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P5_T+P5_T_EX+P5_I+P5_T_229+P5_I_229>=77 .AND. P5_T+P5_T_EX+P5_I+P5_T_229+P5_I_229<80)
      REPL P5_T_42 WITH (80 - (P5_T+P5_T_EX+P5_I+P5_T_229+P5_I_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P6_P+P6_P_229>=117 .AND. P6_P+P6_P_229<120)
      REPL P6_P_42 WITH (120 - (P6_P+P6_P_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P7_P+P7_P_229>=37 .AND. P7_P+P7_P_229<40) 
      REPL P7_P_42 WITH (40 - (P7_P+P7_P_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P8_P+P8_P_229>=37 .AND. P8_P+P8_P_229<40) 
      REPL P8_P_42 WITH (40 - (P8_P+P8_P_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P9_P+P9_P_229>=37 .AND. P9_P+P9_P_229<40) 
      REPL P9_P_42 WITH (40 - (P9_P+P9_P_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
   IF SUB_CNT < 2 .AND. (P10_P+P10_P_229>=37 .AND. P10_P+P10_P_229<40) 
      REPL P10_P_42 WITH (40 - (P10_P+P10_P_229))
      REPL FLG5044 WITH 'Y'
      SUB_CNT = SUB_CNT+1
   ENDIF                
 ENDIF 
 SUB_CNT = 0
RETURN



**********Ord O.5043
proc O5043

****** APPLICABLE ONLY IF NO OTHER BENEFIT IS GIVEN
****** APPLICABLE TO REPEATER STUDENTS AS WELL
**SET TALK ON
**SET STEP ON

IF (P1_T_42+P1_T_45+P1_I_42+P1_I_45+P2_T_42+P2_T_45+P2_I_42+P2_I_45+P3_T_42+P3_T_45;
  +P3_I_42+P3_I_45+P4_T_42+P4_T_45+P4_I_42+P4_I_45+P5_T_42+P5_T_45+P5_I_42+P5_I_45;
  +P6_P_42+P6_P_45+P7_P_42+P7_P_45+P8_P_42+P8_P_45+P9_P_42+P9_P_45+P10_P_42+P10_P_45 = 0)

  do  case
   case cgpi>=8.04 .and. cgpi<8.14
     repl gcgpi_o43 with 8.14-cgpi

   case cgpi>=6.66 .and. cgpi<6.76
     repl gcgpi_o43 with 6.76-cgpi

   case cgpi>=5.97 .and. cgpi<6.07
     repl gcgpi_o43 with 6.07-cgpi

   case cgpi>=5.28 .and. cgpi<5.38
     repl gcgpi_o43 with 5.38-cgpi

  endcase
ENDIF

return



**************
func CAL5042
para MAXMAR
do case
case  MAXMAR<=50
   maxa=2
case  MAXMAR>50.and.MAXMAR<=100
   maxa=3
case  MAXMAR>100.and.MAXMAR<=150
   maxa=4
case  MAXMAR>150.and.MAXMAR<=200
   maxa=5
case  MAXMAR>200.and.MAXMAR<=250
   maxa=6
case  MAXMAR>250.and.MAXMAR<=300
   maxa=7
case  MAXMAR>300.and.MAXMAR<=350
   maxa=8
case  MAXMAR>350.and.MAXMAR<=400
   maxa=9
case  MAXMAR>400
   maxa=10
endcase
retu  maxa



*********
proc RESULT1

**SET TALK ON
**SET STEP ON

failSd=0
M_RESULT=' '

i=1
do putmax
do while i<=TOTHEAD
   if i=1
      min = min1
      SD=&SD1
   endif
   if i=2
      min = min2
      SD=&SD2    &&&-RL2
*      IF MIN = 8
*        LD=&SD1
*      ENDIF
   endif
   if i=3
      min = min3
      SD=&SD3    &&&-RL3
*      IF MIN = 8
*        LD=&SD2
*      ENDIF
   endif
   if i=4
      min = min4
      SD=&SD4    &&&-RL4
*      IF MIN = 8
*        LD=&SD3
*      ENDIF
   endif
   if i=5
      min = min5
      SD=&SD5    &&&-RL5
*      IF MIN = 8
*        LD=&SD4
*      ENDIF
   endif
   if i=6
      min = min6
      SD=&SD6    &&&-RL6
*      IF MIN = 8
*        LD=&SD5
*      ENDIF
   endif
   if i=7
      min = min7
      SD=&SD7    &&&-RL7
*      IF MIN = 8
*        LD=&SD6
*      ENDIF
   endif
   if i=8
      min = min8
      SD=&SD8    &&&-RL8
*      IF MIN = 8
*        LD=&SD7
*      ENDIF
   endif
   if i=9
      min = min9
      SD=&SD9    &&&-RL9
*      IF MIN = 8
*        LD=&SD8
*      ENDIF
   endif
   if i=10
      min = min10
      SD=&SD10    &&&-RL10
*      IF MIN = 8
*        LD=&SD9
*      ENDIF
   endif
   if i=11
      min = min11
      SD=&SD11    &&&-RL11
*      IF MIN = 8
*        LD=&SD10
*      ENDIF
   endif
   if i=12
      min = min12
      SD=&SD12    &&&-RL12
*      IF MIN = 8
*        LD=&SD11
*      ENDIF
   endif
   if i=13
      min = min13
      SD=&SD13    &&&-RL13
*      IF MIN = 8
*        LD=&SD12
*      ENDIF
   endif
   if i=14
      min = min14
      SD=&SD14    &&&-RL14
*      IF MIN = 8
*        LD=&SD13
*      ENDIF
   endif
   if i=15
      min = min15
      SD=&SD15    &&&-RL15
*      IF MIN = 8
*        LD=&SD14
*      ENDIF
   endif
   if i=16
      min = min16
      SD=&SD16    &&&-RL16
*      IF MIN = 8
*        LD=&SD15
*      ENDIF
   endif
   if i=17
      min = min17
      SD=&SD17    &&&-RL17
*      IF MIN = 8
*        LD=&SD16
*      ENDIF
   endif
   if i=18
      min = min18
      SD=&SD18    &&&-RL18
*      IF MIN = 8
*        LD=&SD17
*      ENDIF
   endif
   if i=19
      min = min19
      SD=&SD19    &&&-RL19
*      IF MIN = 8
*        LD=&SD18
*      ENDIF
   endif
   if i=20
      min = min20
      SD=&SD20    &&&-RL20
*      IF MIN = 8
*        LD=&SD19
*      ENDIF
   endif


  if SD < min
	IF MIN = 8
	  IF SD < 50   &&&LD+SD < 50
		failSD=failSD+1

		if i <= 9
		  mr='r'+str(i,1)
		else
		  mr='r'+str(i,2)
		endif
		x=&mr
		if &x # 'A'
		  repl &x with 'F'
		endif
	  ENDIF
	ELSE
	  failSD=failSD+1

      if i <= 9
         mr='r'+str(i,1)
      else
         mr='r'+str(i,2)
      endif
      x=&mr
      if &x # 'A'
         repl &x with 'F'
      endif
	ENDIF
  endif
  i=i+1
enddo

if failSD#0
   M_RESULT='F'
   store 0 to O5042,O50421,O50422,O50423,O50424,O50425,O50426,O50427,O50428,O50429,O504210,O504211
   store 0 to O504212,O504213,O504214,O504215,O504216,O504217,O504218,O504219,O504220
**   store 0 to O229,O2291,O2292,O2293,O2294,O2295,O2296,O2297,O2298,O2299,O22910,O22911
**   store 0 to O22912,O22913,O22914,O22915,O22916,O22917,O22918,O22919,O22920
endif

if failSD=0
   M_RESULT='P'
   retu
endif

i=1
do putmax

do while i<=TOTHEAD
   if i=1
      min = min1
      SD=&SD1
   endif
   if i=2
      min = min2
      SD=&SD2    &&&-RL2
*      IF MIN = 8
*        LD=&SD1
*      ENDIF
   endif
   if i=3
      min = min3
      SD=&SD3    &&&-RL3
*      IF MIN = 8
*        LD=&SD2
*      ENDIF
   endif
   if i=4
      min = min4
      SD=&SD4    &&&-RL4
*      IF MIN = 8
*        LD=&SD3
*      ENDIF
   endif
   if i=5
      min = min5
      SD=&SD5    &&&-RL5
*      IF MIN = 8
*        LD=&SD4
*      ENDIF
   endif
   if i=6
      min = min6
      SD=&SD6    &&&-RL6
*      IF MIN = 8
*        LD=&SD5
*      ENDIF
   endif
   if i=7
      min = min7
      SD=&SD7    &&&-RL7
*      IF MIN = 8
*        LD=&SD6
*      ENDIF
   endif
   if i=8
      min = min8
      SD=&SD8    &&&-RL8
*      IF MIN = 8
*        LD=&SD7
*      ENDIF
   endif
   if i=9
      min = min9
      SD=&SD9    &&&-RL9
*      IF MIN = 8
*        LD=&SD8
*      ENDIF
   endif
   if i=10
      min = min10
      SD=&SD10    &&&-RL10
*      IF MIN = 8
*        LD=&SD9
*      ENDIF
   endif
   if i=11
      min = min11
      SD=&SD11    &&&-RL11
*      IF MIN = 8
*        LD=&SD10
*      ENDIF
   endif
   if i=12
      min = min12
      SD=&SD12    &&&-RL12
*      IF MIN = 8
*        LD=&SD11
*      ENDIF
   endif
   if i=13
      min = min13
      SD=&SD13    &&&-RL13
*      IF MIN = 8
*        LD=&SD12
*      ENDIF
   endif
   if i=14
      min = min14
      SD=&SD14    &&&-RL14
*      IF MIN = 8
*        LD=&SD13
*      ENDIF
   endif
   if i=15
      min = min15
      SD=&SD15    &&&-RL15
*      IF MIN = 8
*        LD=&SD14
*      ENDIF
   endif
   if i=16
      min = min16
      SD=&SD16    &&&-RL16
*      IF MIN = 8
*        LD=&SD15
*      ENDIF
   endif
   if i=17
      min = min17
      SD=&SD17    &&&-RL17
*      IF MIN = 8
*        LD=&SD16
*      ENDIF
   endif
   if i=18
      min = min18
      SD=&SD18    &&&-RL18
*      IF MIN = 8
*        LD=&SD17
*      ENDIF
   endif
   if i=19
      min = min19
      SD=&SD19    &&&-RL19
*      IF MIN = 8
*        LD=&SD18
*      ENDIF
   endif
   if i=20
      min = min20
      SD=&SD20    &&&-RL20
*      IF MIN = 8
*        LD=&SD19
*      ENDIF
   endif

** SET TALK ON
** SET STEP ON

  if SD < min
	IF MIN = 8
	  IF SD < 50   &&&LD+SD < 50
		failSD=failSD+1

		if i <= 9
		  mr='r'+str(i,1)
		else
		  mr='r'+str(i,2)
		endif
		x=&mr
		if &x # 'A'
		  repl &x with 'F'
		endif
	  ENDIF
	ELSE
	  failSD=failSD+1

      if i <= 9
         mr='r'+str(i,1)
      else
         mr='r'+str(i,2)
      endif
      x=&mr
      if &x # 'A'
         repl &x with 'F'
      endif
	ENDIF
  else
	IF MIN = 8
	  IF SD >= 50 .AND. SD < MIN   &&&LD+SD >= 50
	    if i <= 9
	      mr='r'+str(i,1)
	    else
	      mr='r'+str(i,2)
	    endif
	    x=&mr
	    if &x # '+'   
	      repl &x with ' '
	    endif
	  ELSE
	    if i <= 9
	      mr='r'+str(i,1)
	    else
	      mr='r'+str(i,2)
	    endif
	    x=&mr
	    if &x # '+'   
	      repl &x with 'E'
	    endif
	  ENDIF
	ELSE
	  if i <= 9
	    mr='r'+str(i,1)
	  else
	    mr='r'+str(i,2)
	  endif
	  x=&mr
	  if &x # '+'   
	    repl &x with 'E'
	  endif
	ENDIF
  endif
  i=i+1
enddo
return



************
proc fst_229

TOT229 = 10
i=1
do putmax
DO WHILE i<=TOTHEAD
  O229=0
  do case
	case i=1
      maxa = ROUND(max1*0.05,0)    &&&(5% OF MAX)
      max45= ROUND(max1*0.10,0)
      min = min1
      SD = &SD1
      RM = &R1
	case i=2
      maxa = ROUND(max2*0.05,0)
      max45= ROUND(max2*0.10,0)
      min = min2
      SD = &SD2
      RM = &R2
	case i=3
      maxa = ROUND(max3*0.05,0)
      max45= ROUND(max3*0.10,0)
      min = min3
      SD = &SD3
      RM = &R3
	case i=4
      maxa = ROUND(max4*0.05,0)
      max45= ROUND(max4*0.10,0)
      min = min4
      SD = &SD4
      RM = &R4
	case i=5
      maxa = ROUND(max5*0.05,0)
      max45= ROUND(max5*0.10,0)
      min = min5
      SD = &SD5
      RM = &R5
	case i=6
      maxa = ROUND(max6*0.05,0)
      max45= ROUND(max6*0.10,0)
      min = min6
      SD = &SD6
      RM = &R6
	case i=7
      maxa = ROUND(max7*0.05,0)
      max45= ROUND(max7*0.10,0)
      min = min7
      SD = &SD7
      RM = &R7
	case i=8
      maxa = ROUND(max8*0.05,0)
      max45= ROUND(max8*0.10,0)
      min = min8
      SD = &SD8
      RM = &R8
	case i=9
      maxa = ROUND(max9*0.05,0)
      max45= ROUND(max9*0.10,0)
      min = min9
      SD = &SD9
      RM = &R9
	case i=10
      maxa = ROUND(max10*0.05,0)
      max45= ROUND(max10*0.10,0)
      min = min10
      SD = &SD10
      RM = &R10
	case i=11
      maxa = ROUND(max11*0.05,0)
      max45= ROUND(max11*0.10,0)
      min = min11
      SD = &SD11
      RM = &R11
	case i=12
      maxa = ROUND(max12*0.05,0)
      max45= ROUND(max12*0.10,0)
      min = min12
      SD = &SD12
      RM = &R12
	case i=13
      maxa = ROUND(max13*0.05,0)
      max45= ROUND(max13*0.10,0)
      min = min13
      SD = &SD13
      RM = &R13
	case i=14
      maxa = ROUND(max14*0.05,0)
      max45= ROUND(max14*0.10,0)
      min = min14
      SD = &SD14
      RM = &R14
	case i=15
      maxa = ROUND(max15*0.05,0)
      max45= ROUND(max15*0.10,0)
      min = min15
      SD = &SD15
      RM = &R15
	case i=16
      maxa = ROUND(max16*0.05,0)
      max45= ROUND(max16*0.10,0)
      min = min16
      SD = &SD16
      RM = &R16
	case i=17
      maxa = ROUND(max17*0.05,0)
      max45= ROUND(max17*0.10,0)
      min = min17
      SD = &SD17
      RM = &R17
	case i=18
      maxa = ROUND(max18*0.05,0)
      max45= ROUND(max18*0.10,0)
      min = min18
      SD = &SD18
      RM = &R18
    case i=19
      maxa = ROUND(max19*0.05,0)
      max45= ROUND(max19*0.10,0)
      min = min19
      SD = &SD19
      RM = &R19
	case i=20
      maxa = ROUND(max20*0.05,0)
      max45= ROUND(max20*0.10,0)
      min = min20
      SD = &SD20
      RM = &R20
	endcase
	

   if max < max45   &&& MINIMUM MARKS WILL BE GIVEN
      max45 = max
   endif

	min29 = min-max45-maxa
	IF BETWEEN(SD,min29,min-1) .AND. RM # '+' .AND. (TOT229 >= maxa  .OR. TOT229 >= min-SD) &&&  .OR. tot229 >= min-SD-max45)
	  IF SD <= min-maxa
**         IF tot229 >= maxa
            o229 = maxa
**         ELSE
**            o229 = tot229
**         ENDIF
	  ELSE
	    O229 = min-SD
	  ENDIF
	  TOT229 = TOT229-O229
	ENDIF

	do case
	  case i=1
	    IF O91 # ' '
	      repl &O91 with O229
	    ENDIF
		O2291 = O229

	  case i=2
	    IF O92 # ' '
	      repl &O92 with O229
	    ENDIF
		O2292 = O229

	  case i=3
	    IF O93 # ' '
	      repl &O93 with O229
	    ENDIF
		O2293 = O229

	  case i=4
	    IF O94 # ' '
	      repl &O94 with O229
	    ENDIF
		O2294 = O229

	  case i=5
	    IF O95 # ' '
	      repl &O95 with O229
	    ENDIF
		O2295 = O229

	  case i=6
	    IF O96 # ' '
	      repl &O96 with O229
	    ENDIF
		O2296 = O229

	  case i=7
	    IF O97 # ' '
	      repl &O97 with O229
	    ENDIF
		O2297 = O229

	  case i=8
	    IF O98 # ' '
	      repl &O98 with O229
	    ENDIF
		O2298 = O229

	  case i=9
	    IF O99 # ' '
	      repl &O99 with O229
	    ENDIF
		O2299 = O229

	  case i=10
	    IF O910 # ' '
	      repl &O910 with O229
	    ENDIF
		O22910 = O229

	  case i=11
	    IF O911 # ' '
	      repl &O911 with O229
	    ENDIF
		O22911 = O229

	  case i=12
	    IF O912 # ' '
	      repl &O912 with O229
	    ENDIF
		O22912 = O229

	  case i=13
	    IF O913 # ' '
	      repl &O913 with O229
	    ENDIF
		O22913 = O229

	  case i=14
	    IF O914 # ' '
	      repl &O914 with O229
	    ENDIF
		O22914 = O229

	  case i=15
	    IF O915 # ' '
	      repl &O915 with O229
	    ENDIF
		O22915 = O229

	  case i=16
	    IF O916 # ' '
	      repl &O916 with O229
	    ENDIF
		O22916 = O229

	  case i=17
	    IF O917 # ' '
	      repl &O917 with O229
	    ENDIF
		O22917 = O229

	  case i=18
	    IF O918 # ' '
	      repl &O918 with O229
	    ENDIF
		O22918 = O229

	  case i=19
	    IF O919 # ' '
	      repl &O919 with O229
	    ENDIF
		O22919 = O229

	  case i=20
	    IF O920 # ' '
	      repl &O920 with O229
	    ENDIF
		O22920 = O229
  endcase

  i=i+1
ENDDO

mtot229 = tot229
if mtot229<= 0
   mtot229 = 0
endif
repl tot_229 with mtot229


return


******* Procedure For Overall Grade Calculation for Theory and Pract
Proc GRADE_CAL

SUMGPT=0
sumceT=0
SGPI = 0

*** Subject 1 Start
SELE 2
SEEK STR(A->P1_CD,2)
IF FOUND()
  CRT = CREDITS

  SELE 1
  if FLG5044='Y'
      REPL GTH1 WITH gphh((p1_T+p1_T_ex+P1_T_229+p1_T_45)*(4/3))
  else
      REPL GTH1 WITH gphh((p1_T+p1_T_ex+p1_T_229+p1_T_42+p1_T_45)*(4/3))
  endif

**  if P1_I_rm$' E+'
	  REPL GIN1 WITH gphh((p1_I+P1_I_229+p1_I_42+p1_I_45)*4)
**  endif

  if P1_T_rm$' E+' .AND. P1_I_rm$' E+'
    REPL GR1 WITH gphh(p1_T+p1_T_ex+P1_T_229+P1_T_42+p1_T_45+p1_I+P1_I_229+p1_I_42+p1_I_45)
    REPL GP1 WITH gphh1(p1_T+p1_T_ex+P1_T_229+P1_T_42+p1_T_45+p1_I+P1_I_229+p1_I_42+p1_I_45)
    IF GR1#'F'
      REPL CR1 WITH CRT
    ELSE
      REPL CR1 WITH 0
    ENDIF
    SUMGPT=SUMGPT+(gphh1(p1_T+p1_T_ex+P1_T_229+P1_T_42+p1_T_45+p1_I+P1_I_229+p1_I_42+p1_I_45) * CRT)
    sumcet=sumcet+CRT
  else
    REPL GR1 WITH ' '
    REPL GP1 WITH 0
    REPL CR1 WITH 0
  endif
ENDIF
*** Subject 1 End


*** Subject 2 Start
SELE 2
SEEK STR(A->P2_CD,2)
IF FOUND()
  CRT = CREDITS

  SELE 1
  if FLG5044='Y'
      REPL GTH2 WITH gphh((p2_T+p2_T_ex+P2_T_229+p2_T_45)*(4/3))
  else
      REPL GTH2 WITH gphh((p2_T+p2_T_ex+P2_T_229+p2_T_42+p2_T_45)*(4/3))
  endif

**  if P2_I_rm$' E+'
	  REPL GIN2 WITH gphh((p2_I+P2_I_229+p2_I_42+p2_I_45)*4)
**  endif

  if P2_T_rm$' E+' .AND. P2_I_rm$' E+'
    REPL GR2 WITH gphh(p2_T+p2_T_ex+P2_T_229+P2_T_42+p2_T_45+p2_I+P2_I_229+p2_I_42+p2_I_45)
    REPL GP2 WITH gphh1(p2_T+p2_T_ex+P2_T_229+P2_T_42+p2_T_45+p2_I+P2_I_229+p2_I_42+p2_I_45)
    IF GR2#'F'
      REPL CR2 WITH CRT
    ELSE
      REPL CR2 WITH 0
    ENDIF
    SUMGPT=SUMGPT+(gphh1(p2_T+p2_T_ex+P2_T_229+P2_T_42+p2_T_45+p2_I+P2_I_229+p2_I_42+p2_I_45) * CRT)
    sumcet=sumcet+CRT
  else
    REPL GR2 WITH ' '
    REPL GP2 WITH 0
    REPL CR2 WITH 0
  endif
ENDIF
*** Subject 2 End


*** Subject 3 Start
SELE 2
SEEK STR(A->P3_CD,2)
IF FOUND()
  CRT = CREDITS

  SELE 1
  if FLG5044='Y'
      REPL GTH3 WITH gphh((p3_T+p3_T_ex+P3_T_229+p3_T_45)*(4/3))
  else
      REPL GTH3 WITH gphh((p3_T+p3_T_ex+P3_T_229+p3_T_42+p3_T_45)*(4/3))
  endif

**  if P3_I_rm$' E+'
	  REPL GIN3 WITH gphh((p3_I+P3_I_229+p3_I_42+p3_I_45)*4)
**  endif

  if P3_T_rm$' E+' .AND. P3_I_rm$' E+'
    REPL GR3 WITH gphh(p3_T+p3_T_ex+P3_T_229+P3_T_42+p3_T_45+p3_I+P3_I_229+p3_I_42+p3_I_45)
    REPL GP3 WITH gphh1(p3_T+p3_T_ex+P3_T_229+P3_T_42+p3_T_45+p3_I+P3_I_229+p3_I_42+p3_I_45)
    IF GR3#'F'
      REPL CR3 WITH CRT
    ELSE
      REPL CR3 WITH 0
    ENDIF
    SUMGPT=SUMGPT+(gphh1(p3_T+p3_T_ex+P3_T_229+P3_T_42+p3_T_45+p3_I+P3_I_229+p3_I_42+p3_I_45) * CRT)
    sumcet=sumcet+CRT
  else
    REPL GR3 WITH ' '
    REPL GP3 WITH 0
    REPL CR3 WITH 0
  endif
ENDIF
*** Subject 3 End


*** Subject 4 Start
SELE 2
SEEK STR(A->P4_CD,2)
IF FOUND()
  CRT = CREDITS

  SELE 1
  if FLG5044='Y'
    REPL GTH4 WITH gphh((p4_T+p4_T_ex+P4_T_229+p4_T_45)*(4/3))
  else
    REPL GTH4 WITH gphh((p4_T+p4_T_ex+P4_T_229+p4_T_42+p4_T_45)*(4/3))
  endif

**  if P4_I_rm$' E+'
	REPL GIN4 WITH gphh((p4_I+P4_I_229+p4_I_42+p4_I_45)*4)
**  endif

  if P4_T_rm$' E+' .AND. P4_I_rm$' E+'
    REPL GR4 WITH gphh(p4_T+p4_T_ex+P4_T_229+P4_T_42+p4_T_45+p4_I+P4_I_229+p4_I_42+p4_I_45)
    REPL GP4 WITH gphh1(p4_T+p4_T_ex+P4_T_229+P4_T_42+p4_T_45+p4_I+P4_I_229+p4_I_42+p4_I_45)
    IF GR4#'F'
      REPL CR4 WITH CRT
    ELSE
      REPL CR4 WITH 0
    ENDIF
    SUMGPT=SUMGPT+(gphh1(p4_T+p4_T_ex+P4_T_229+P4_T_42+p4_T_45+p4_I+P4_I_229+p4_I_42+p4_I_45) * CRT)
    sumcet=sumcet+CRT
  else
    REPL GR4 WITH ' '
    REPL GP4 WITH 0
    REPL CR4 WITH 0
  endif
ENDIF
*** Subject 4 End


*** Subject 5 Start
SELE 2
SEEK STR(A->P5_CD,2)
IF FOUND()
  CRT = CREDITS

  SELE 1
  if FLG5044='Y'
    REPL GTH5 WITH gphh((p5_T+p5_T_ex+P5_T_229+p5_T_45)*(4/3))
  else
    REPL GTH5 WITH gphh((p5_T+p5_T_ex+P5_T_229+p5_T_42+p5_T_45)*(4/3))
  endif

**  if P5_I_rm$' E+'
	REPL GIN5 WITH gphh((p5_I+P5_I_229+p5_I_42+p5_I_45)*4)
**  endif

  if P5_T_rm$' E+' .AND. P5_I_rm$' E+'
    REPL GR5 WITH gphh(p5_T+p5_T_ex+P5_T_229+P5_T_42+p5_T_45+p5_I+P5_I_229+p5_I_42+p5_I_45)
    REPL GP5 WITH gphh1(p5_T+p5_T_ex+P5_T_229+P5_T_42+p5_T_45+p5_I+P5_I_229+p5_I_42+p5_I_45)
    IF GR5#'F'
      REPL CR5 WITH CRT
    ELSE
      REPL CR5 WITH 0
    ENDIF
    SUMGPT=SUMGPT+(gphh1(p5_T+p5_T_ex+P5_T_229+P5_T_42+p5_T_45+p5_I+P5_I_229+p5_I_42+p5_I_45) * CRT)
    sumcet=sumcet+CRT
  else
    REPL GR5 WITH ' '
    REPL GP5 WITH 0
    REPL CR5 WITH 0
  endif
ENDIF
*** Subject 5 End


*** Subject 6 Start
SELE 2
SEEK STR(A->P6_CD,2)
IF FOUND()
  CRI = CREDITS

  SELE 1
  if P6_P_rm$' E+'
	 REPL GR6 WITH gphh((P6_P+P6_P_229+P6_P_42+P6_P_45)*(2/3))
	 REPL GP6 WITH gphh1((P6_P+P6_P_229+P6_P_42+P6_P_45)*(2/3))
	 IF GR6#'F'
	   REPL CR6 WITH CRI
	 ELSE
	   REPL CR6 WITH 0
	 ENDIF
	 SUMGPT=SUMGPT+(gphh1((P6_P+P6_P_229+P6_P_42+P6_P_45)*(2/3)) * CRI)
     sumcet=sumcet+CRI
  else
    REPL GR6 WITH 'F'
    REPL GP6 WITH 0
    REPL CR6 WITH 0
  endif
ENDIF
*** Subject 6 End


*** Subject 7 Start
SELE 2
SEEK STR(A->P7_CD,2)
IF FOUND()
  CRI = CREDITS

  SELE 1
  if P7_P_rm$' E+'
	 REPL GR7 WITH gphh((P7_P+P7_P_229+P7_P_42+P7_P_45)*2)
	 REPL GP7 WITH gphh1((P7_P+P7_P_229+P7_P_42+P7_P_45)*2)
	 IF GR7#'F'
	   REPL CR7 WITH CRI
	 ELSE
	   REPL CR7 WITH 0
	 ENDIF
	 SUMGPT=SUMGPT+(gphh1((P7_P+P7_P_229+P7_P_42+P7_P_45)*2) * CRI)
     sumcet=sumcet+CRI
  else
    REPL GR7 WITH 'F'
    REPL GP7 WITH 0
    REPL CR7 WITH 0
  endif
ENDIF
*** Subject 7 End


*** Subject 8 Start
SELE 2
SEEK STR(A->P8_CD,2)
IF FOUND()
  CRI = CREDITS

  SELE 1
  if P8_P_rm$' E+'
	 REPL GR8 WITH gphh((P8_P+P8_P_229+P8_P_42+P8_P_45)*2)
	 REPL GP8 WITH gphh1((P8_P+P8_P_229+P8_P_42+P8_P_45)*2)
	 IF GR8#'F'
	   REPL CR8 WITH CRI
	 ELSE
	   REPL CR8 WITH 0
	 ENDIF
	 SUMGPT=SUMGPT+(gphh1((P8_P+P8_P_229+P8_P_42+P8_P_45)*2) * CRI)
     sumcet=sumcet+CRI
  else
    REPL GR8 WITH 'F'
    REPL GP8 WITH 0
    REPL CR8 WITH 0
  endif
ENDIF
*** Subject 8 End


*** Subject 9 Start
SELE 2
SEEK STR(A->P9_CD,2)
IF FOUND()
  CRI = CREDITS

  SELE 1
  if P9_P_rm$' E+'
	 REPL GR9 WITH gphh((P9_P+P9_P_229+P9_P_42+P9_P_45)*2)
	 REPL GP9 WITH gphh1((P9_P+P9_P_229+P9_P_42+P9_P_45)*2)
	 IF GR9#'F'
	   REPL CR9 WITH CRI
	 ELSE
	   REPL CR9 WITH 0
	 ENDIF
	 SUMGPT=SUMGPT+(gphh1((P9_P+P9_P_229+P9_P_42+P9_P_45)*2) * CRI)
     sumcet=sumcet+CRI
  else
    REPL GR9 WITH 'F'
    REPL GP9 WITH 0
    REPL CR9 WITH 0
  endif
ENDIF
*** Subject 9 End


*** Subject 10 Start
SELE 2
SEEK STR(A->P10_CD,2)
IF FOUND()
  CRI = CREDITS

  SELE 1
  if P10_P_rm$' E+'
	 REPL GR10 WITH gphh((P10_P+P10_P_229+P10_P_42+P10_P_45)*2)
	 REPL GP10 WITH gphh1((P10_P+P10_P_229+P10_P_42+P10_P_45)*2)
	 IF GR10#'F'
	   REPL CR10 WITH CRI
	 ELSE
	   REPL CR10 WITH 0
	 ENDIF
	 SUMGPT=SUMGPT+(gphh1((P10_P+P10_P_229+P10_P_42+P10_P_45)*2) * CRI)
     sumcet=sumcet+CRI
  else
    REPL GR10 WITH 'F'
    REPL GP10 WITH 0
    REPL CR10 WITH 0
  endif
ENDIF
*** Subject 10 End

SELE 1

RETURN



*********
proc o_229
rtot_229 = 10
i=1
do putmax

DO WHILE i<=TOTHEAD
  do case
	case i=1
	  IF &SD1 < min1
        IF MIN1 <= &PSD1+ROUND(MAX1*0.05,0) .AND. RTOT_229 > ROUND(MAX1*0.05,0)
           IF (MIN1-&PSD1) > 0
              REPL &O91 WITH (MIN1-&PSD1)
              O2291=&O91
           ENDIF
        ELSE
   		   repl &O91 with 0
   		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O91

	case i=2
	  IF &SD2 < min2
        IF MIN2 <= &PSD2+ROUND(MAX2*0.05,0) .AND. RTOT_229 > ROUND(MAX2*0.05,0)
           IF (MIN2-&PSD2) > 0
              REPL &O92 WITH (MIN2-&PSD2)
              O2292=&O92
           ENDIF
        ELSE
		   repl &O92 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O92

	case i=3
	  IF &SD3 < min3
        IF MIN3 <= &PSD3+ROUND(MAX3*0.05,0) .AND. RTOT_229 > ROUND(MAX3*0.05,0)
           IF (MIN3-&PSD3) > 0
              REPL &O93 WITH (MIN3-&PSD3)
              O2293=&O93
           ENDIF
        ELSE
		   repl &O93 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O93

	case i=4
	  IF &SD4 < min4
        IF MIN4 <= &PSD4+ROUND(MAX4*0.05,0) .AND. RTOT_229 > ROUND(MAX4*0.05,0)
           IF (MIN4-&PSD4) > 0
              REPL &O94 WITH (MIN4-&PSD4)
              O2294=&O94
           ENDIF
        ELSE
		   repl &O94 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O94

	case i=5
	  IF &SD5 < min5
        IF MIN5 <= &PSD5+ROUND(MAX5*0.05,0) .AND. RTOT_229 > ROUND(MAX5*0.05,0)
           IF (MIN5-&PSD5) > 0
              REPL &O95 WITH (MIN5-&PSD5)
              O2295=&O95
           ENDIF
        ELSE
		   repl &O95 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O95

	case i=6
	  IF &SD6 < min6
        IF MIN6 <= &PSD6+ROUND(MAX6*0.05,0) .AND. RTOT_229 > ROUND(MAX6*0.05,0)
           IF (MIN6-&PSD6) > 0
              REPL &O96 WITH (MIN6-&PSD6)
              O2296=&O96
           ENDIF
        ELSE
		   repl &O96 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O96

	case i=7
	  IF &SD7 < min7
        IF MIN7 <= &PSD7+ROUND(MAX7*0.05,0) .AND. RTOT_229 > ROUND(MAX7*0.05,0)
           IF (MIN7-&PSD7) > 0
              REPL &O97 WITH (MIN7-&PSD7)
              O2297=&O97
           ENDIF
        ELSE
		   repl &O97 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O97

	case i=8
	  IF &SD8 < min8
        IF MIN8 <= &PSD8+ROUND(MAX8*0.05,0) .AND. RTOT_229 > ROUND(MAX8*0.05,0)
           IF (MIN8-&PSD8) > 0
              REPL &O98 WITH (MIN8-&PSD8)
              O2298=&O98
           ENDIF
        ELSE
		   repl &O98 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O98

	case i=9
	  IF &SD9 < min9
        IF MIN9 <= &PSD9+ROUND(MAX9*0.05,0) .AND. RTOT_229 > ROUND(MAX9*0.05,0)
           IF (MIN9-&PSD9) > 0
              REPL &O99 WITH (MIN9-&PSD9)
              O2299=&O99
           ENDIF
        ELSE
		   repl &O99 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O99

	case i=10
	  IF &SD10 < min10
        IF MIN10 <= &PSD10+ROUND(MAX10*0.05,0) .AND. RTOT_229 > ROUND(MAX10*0.05,0)
           IF (MIN10-&PSD10) > 0
              REPL &O910 WITH (MIN10-&PSD10)
              O22910=&O910
           ENDIF
        ELSE
		   repl &O910 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O910

	case i=11
	  IF &SD11 < min11
        IF MIN11 <= &PSD11+ROUND(MAX11*0.05,0) .AND. RTOT_229 > ROUND(MAX11*0.05,0)
           IF (MIN11-&PSD11) > 0
              REPL &O911 WITH (MIN11-&PSD11)
              O22911=&O911
           ENDIF
        ELSE
		   repl &O911 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O911

	case i=12
	  IF &SD12 < min12
        IF MIN12 <= &PSD12+ROUND(MAX12*0.05,0) .AND. RTOT_229 > ROUND(MAX12*0.05,0)
           IF (MIN12-&PSD12) > 0
              REPL &O912 WITH (MIN12-&PSD12)
              O22912=&O912
           ENDIF
        ELSE
		   repl &O912 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O912

	case i=13
	  IF &SD13 < min13
        IF MIN13 <= &PSD13+ROUND(MAX13*0.05,0) .AND. RTOT_229 > ROUND(MAX13*0.05,0)
           IF (MIN13-&PSD13) > 0
              REPL &O913 WITH (MIN13-&PSD13)
              O22913=&O913
           ENDIF
        ELSE
      	   repl &O913 with 0
        ENDIF
	  endif
	  rtot_229 = rtot_229 - &O913

	case i=14
	  IF &SD14 < min14
        IF MIN14 <= &PSD14+ROUND(MAX14*0.05,0) .AND. RTOT_229 > ROUND(MAX14*0.05,0)
           IF (MIN14-&PSD14) > 0
              REPL &O914 WITH (MIN14-&PSD14)
              O22914=&O914
           ENDIF
        ELSE
		   repl &O914 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O914

	case i=15
	  IF &SD15 < min15
        IF MIN15 <= &PSD15+ROUND(MAX15*0.05,0) .AND. RTOT_229 > ROUND(MAX15*0.05,0)
           IF (MIN15-&PSD15) > 0
              REPL &O915 WITH (MIN15-&PSD15)
              O22915=&O915
           ENDIF
        ELSE
		   repl &O915 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O915

	case i=16
	  IF &SD16 < min16
        IF MIN16 <= &PSD16+ROUND(MAX16*0.05,0) .AND. RTOT_229 > ROUND(MAX16*0.05,0)
           IF (MIN16-&PSD16) > 0
              REPL &O916 WITH (MIN16-&PSD16)
              O22916=&O916
           ENDIF
        ELSE
		   repl &O916 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O916

	case i=17
	  IF &SD17 < min17
        IF MIN17 <= &PSD17+ROUND(MAX17*0.05,0) .AND. RTOT_229 > ROUND(MAX17*0.05,0)
           IF (MIN17-&PSD17) > 0
              REPL &O917 WITH (MIN17-&PSD17)
              O22917=&O917
           ENDIF
        ELSE
		   repl &O917 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O917

	case i=18
	  IF &SD18 < min18
        IF MIN18 <= &PSD18+ROUND(MAX18*0.05,0) .AND. RTOT_229 > ROUND(MAX18*0.05,0)
           IF (MIN18-&PSD18) > 0
              REPL &O918 WITH (MIN18-&PSD18)
              O22918=&O918
           ENDIF
        ELSE
		   repl &O918 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O918

    case i=19
	  IF &SD19 < min19
        IF MIN19 <= &PSD19+ROUND(MAX19*0.05,0) .AND. RTOT_229 > ROUND(MAX19*0.05,0)
           IF (MIN19-&PSD19) > 0
              REPL &O919 WITH (MIN19-&PSD19)
              O22919=&O919
           ENDIF
        ELSE
		   repl &O919 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O919

	case i=20
	  IF &SD20 < min20
        IF MIN20 <= &PSD20+ROUND(MAX20*0.05,0) .AND. RTOT_229 > ROUND(MAX20*0.05,0)
           IF (MIN20-&PSD20) > 0
              REPL &O920 WITH (MIN20-&PSD20)
              O22920=&O920
           ENDIF
        ELSE
		   repl &O920 with 0
		ENDIF
	  endif
	  rtot_229 = rtot_229 - &O920
  endcase

  i=i+1
ENDDO

repl tot_229 with rtot_229
return



************
Proc putmax
   TOTHEAD= 15
   MAX = ROUND((850/100),0)

retu


******************
func gphh
para mrk111
do case
case  mrk111>=80
   gg='O'
   GGP=10
case  mrk111>=70
   gg='A+'
   GGP=9
case  mrk111>=60
   gg='A'
   GGP=8
case  mrk111>=55
   gg='B+'
   GGP=7
case  mrk111>=50
   gg='B'
   GGP=6
case  mrk111>=45
   gg='C'
   GGP=5
case  mrk111>=40
   gg='D'
   GGP=4
case  mrk111<40
   gg='F'
   GGP=0
endcase
   
retu  GG


******************
func gphh1
para mrk111
do case
case  mrk111>=80
   gg='O'
   GGP=10
case  mrk111>=70
   gg='A+'
   GGP=9
case  mrk111>=60
   gg='A'
   GGP=8
case  mrk111>=55
   gg='B+'
   GGP=7
case  mrk111>=50
   gg='B'
   GGP=6
case  mrk111>=45
   gg='C'
   GGP=5
case  mrk111>=40
   gg='D'
   GGP=4
case  mrk111<40
   gg='F'
   GGP=0
endcase
   
retu  GGP


*****
*****
