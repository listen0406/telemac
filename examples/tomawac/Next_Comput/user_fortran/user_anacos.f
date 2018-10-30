!                    **********************
                     SUBROUTINE USER_ANACOS
!                    **********************
!
     &( UC    , VC    , X     , Y     , NPOIN2 )
!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!brief    SPECIFIES A ! STATIONARY ! ANALYTICAL CURRENT.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D
!| UC             |<--| CURRENT VELOCITY ALONG X AT THE MESH POINTS
!| VC             |<--| CURRENT VELOCITY ALONG Y AT THE MESH POINTS
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_USER_ANACOS => USER_ANACOS
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             ::  NPOIN2
      DOUBLE PRECISION, INTENT(IN)    ::  X (NPOIN2) , Y (NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) ::  UC(NPOIN2) , VC(NPOIN2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  II
      DOUBLE PRECISION R0, RR, B, R1, UM, UU1, UR
!
!-----------------------------------------------------------------------
!
      R0=10.D3
      B=0.3
      R1=R0/2.D0*(1+SQRT(1-2*B**2))
      UM=1.D0
      UU1=UM*EXP(-((R1-R0)/B/R0)**2)
!
      DO II=1,NPOIN2
        RR=SQRT(X(II)**2+Y(II)**2)
        IF (RR.LE.R1) THEN
          UR=UU1*RR/R1
        ELSE
          UR=UM*EXP(-((RR-R0)/(B*R0))**2)
        ENDIF
        IF (RR.EQ.0.D0) THEN
          UC(II)=0.D0
          VC(II)=0.D0
        ELSE
          UC(II)=UR*Y(II)/RR
          VC(II)=-UR*X(II)/RR
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
