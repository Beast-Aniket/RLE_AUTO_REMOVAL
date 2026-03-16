set dele on
set talk on
set step Off
set conf oFF
exam=space(3)
set devi to scree
clea
@ 10,10 say "EXAM : "
@ 10,17 get exam pict "!!!"
read
!DEL GRACE*.TXT
mfile = exam+"MRK"
set safe off

sele 1
use &mfile
inde on seat_no to seat
use &mfile inde seat

MFILE2 = EXAM+"GRA"

sele 2
use  &MFILE2
inde on STR(pcode,1)+STR(SUBCD,2)  to  s
use &MFILE2 inde s
brow
set filt to branch=exam

set safe on
********MODIFIED FOR BAF, BBI & BFM (CBCS)
sele 1
go top
do  while  .not. eof()
  SELE 2
  go top
  do case

     case  exam='BI5' .OR. exam='BA5' .OR. exam='BF5'

        seek  '1'+str(a->p1_cd,2)
        if  a->p1_cd = 1 .and. (30-(a->p1_t) <= b->grace .and. a->p1_t < 30)
           repl a->p1_t_ex with 30-(a->p1_t)
        endif
                  
        seek  '2'+str(a->p2_cd,2)
        if  a->p2_cd = 2 .and. (30-(a->p2_t) <= b->grace .and. a->p2_t < 30)
           repl a->p2_t_ex with 30-(a->p2_t)
        endif
      
        seek  '3'+str(a->p3_cd,2)
        if  (a->p3_cd = 3  .or. a->p3_cd = 4 .or. a->P3_CD = 5) .and. (30-(a->p3_t) <= b->grace .and. a->p3_t < 30)
           repl a->p3_t_ex with 30-(a->p3_t)
        endif
      
        seek  '4'+str(a->p4_cd,2)
        if  (a->p4_cd = 4  .or. a->p4_cd = 5 .or. a->P4_CD = 6) .and. (30-(a->p4_t) <= b->grace .and. a->p4_t < 30)
           repl a->p4_t_ex with 30-(a->p4_t)
        endif
      
        seek  '5'+str(a->p5_cd,2)
        if  (a->p5_cd = 5  .or. a->p5_cd = 6 .or. a->P5_CD = 7) .and. (30-(a->p5_t) <= b->grace .and. a->p5_t < 30)
           repl a->p5_t_ex with 30-(a->p5_t)
        endif
      
        seek  '6'+str(a->p6_cd,2)
        if  (a->p6_cd = 6  .or. a->p6_cd = 7 .or. a->P6_CD = 8) .and. (30-(a->p6_t) <= b->grace .and. a->p6_t < 30)
           repl a->p6_t_ex with 30-(a->p6_t)
        endif


     case  exam='BI6' .OR. exam='BA6' .OR. exam='BF6'

        seek  '1'+str(a->p1_cd,2)
        if  a->p1_cd = 1 .and. (30-(a->p1_t) <= b->grace .and. a->p1_t < 30)
           repl a->p1_t_ex with 30-(a->p1_t)
        endif
                  
        seek  '2'+str(a->p2_cd,2)
        if  (a->p2_cd = 2 .or. a->p2_cd = 3 .or. a->P2_CD = 4) .and. (30-(a->p2_t) <= b->grace .and. a->p2_t < 30)
           repl a->p2_t_ex with 30-(a->p2_t)
        endif
      
        seek  '3'+str(a->p3_cd,2)
        if  (a->p3_cd = 3 .or. a->p3_cd = 4 .or. a->P3_CD = 5) .and. (30-(a->p3_t) <= b->grace .and. a->p3_t < 30)
           repl a->p3_t_ex with 30-(a->p3_t)
        endif
      
        seek  '4'+str(a->p4_cd,2)
        if  (a->p4_cd = 4 .or. a->p4_cd = 5 .or. a->P4_CD = 6) .and. (30-(a->p4_t) <= b->grace .and. a->p4_t < 30)
           repl a->p4_t_ex with 30-(a->p4_t)
        endif
      
        seek  '5'+str(a->p5_cd,2)
        if  (a->p5_cd = 5 .or. a->p5_cd = 6 .or. a->P5_CD = 7) .and. (30-(a->p5_t) <= b->grace .and. a->p5_t < 30)
           repl a->p5_t_ex with 30-(a->p5_t)
        endif
      

    otherwise
        wait "Case has to be added for this Exam" 

   endcase
   
   ****
   sele 1
   skip
   ? SEAT_NO
enddo


sele 1
use &mfile
index on str(p1_cd)+str(p1_t_ex) to x1
go top
list off seat_no,p1_cd,p1_t,p1_t_ex,p1_t_rm for p1_t_ex > 0  to  grace1.txt


sele 1
use &mfile
index on str(p2_cd)+str(p2_t_ex) to x2
go top
list off seat_no,p2_cd,p2_t,p2_t_ex,p2_t_rm for p2_t_ex > 0  to  grace2.txt


sele 1
use &mfile
index on str(p3_cd)+str(p3_t_ex) to x3
go top
list off seat_no,p3_cd,p3_t,p3_t_ex,p3_t_rm for p3_t_ex > 0  to  grace3.txt


sele 1
use &mfile
index on str(p4_cd)+str(p4_t_ex) to x4
go top
list off seat_no,p4_cd,p4_t,p4_t_ex,p4_t_rm for p4_t_ex > 0  to  grace4.txt


sele 1
use &mfile
index on str(p5_cd)+str(p5_t_ex) to x5
go top
list off seat_no,p5_cd,p5_t,p5_t_ex,p5_t_rm for p5_t_ex > 0  to  grace5.txt


sele 1
use &mfile
index on str(p6_cd)+str(p6_t_ex) to x6
go top
list off seat_no,p6_cd,p6_t,p6_t_ex,p6_t_rm for p6_t_ex > 0  to  grace6.txt


return

*: EOF: GRACING.PRG
