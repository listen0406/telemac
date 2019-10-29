!                *****************************
                 SUBROUTINE  SAVEWSETIMESERIAL
!                *****************************
!
     &  (IRCH,NREF,WSELV,WSEMIN,WSERD,MAXBRK,NBKDTM,NPOIN,H,ZF,
     &   THIFEM,ROI)
!
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief   SAVES TIME SERIES OF ELEVATION. USED AS CRITERION FOR BREAKUP 
!
!history  FENGBIN.(UK) S. BOURBAN & R. ATA
!+        24/12/2018
!+        V8P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->|
!| WINDX,WINDY    |-->|
!| PLUIE          |-->|
!| MESH           |-->|
!| MAXFRO         |-->|
!| MARDAT,MARTIM  |-->|
!| NPOIN          |-->|
!| NELEM,NELMAX   |-->|
!| CHESTR         |-->|
!| U              |-->|
!| V              |-->|
!| H              |-->|
!| X,Y            |-->|
!| INDT          |-->| INDEX OF TEMPERATURE IN TRACER TABLE
!| T              |-->| TABLE OF ALL TRACERS (TEMPERATURE,FRAZIL,ETC.)
!| T1,T2,T3       |<->| WORKING ARRAYS
!| ZF             |-->| BATHYMTRY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IRCH,NREF,NPOIN,NBKDTM,MAXBRK
      DOUBLE PRECISION,INTENT(IN) :: H(NPOIN),ZF(NPOIN),THIFEM(NPOIN) 
      DOUBLE PRECISION,INTENT(IN) :: ROI
      DOUBLE PRECISION,INTENT(INOUT) :: WSELV,WSEMIN
      DOUBLE PRECISION,INTENT(INOUT) :: WSERD(MAXBRK,10*MAXBRK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,J
      DOUBLE PRECISION :: WSER,HW,HMIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
        WSEMIN = 1.0E5
        HMIN = 1.0E-4
        K = 0

        DO 10 J = 1, NBKDTM
            WSER = WSERD(IRCH,J)
            IF (WSER.GT.0.0) THEN
              K = K + 1
              IF (WSER.LT.WSEMIN) WSEMIN = WSER
            END IF
 10     CONTINUE

!       WATER SURFACE ELEVATION
        HW = AMAX1(H(NREF),HMIN)
        WSELV = HW + ZF(NREF) + ROI*THIFEM(NREF)
        IF (K.EQ.0) THEN
            WSERD(IRCH,1) = WSELV
            WSEMIN = WSELV
        ELSEIF (K.LT.NBKDTM) THEN
            WSERD(IRCH,K+1) = WSELV
        ELSE
          DO 15 J = 1, NBKDTM - 1
              WSERD(IRCH,J) = WSERD(IRCH,J+1)
15        CONTINUE
          WSERD(IRCH,NBKDTM) = WSELV
        END IF


        RETURN
        END SUBROUTINE SAVEWSETIMESERIAL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
