C     The first DO is an assignment. The second starts a loop.
      PROGRAM CARDS
      IMPLICIT NONE
      REAL DO10I
      INTEGER I, TOTAL
      DO 10 I = 1.10
      TOTAL = 0
      DO 10 I = 1,10
         TO TAL = TO
*        A continuation inside the name TOTAL.
     +             TAL + I
   10 CONTINUE
      PRINT *, DO10I, TOTAL
      END
