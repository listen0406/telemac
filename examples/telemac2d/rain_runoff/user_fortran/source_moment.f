!                    ************************
                     SUBROUTINE SOURCE_MOMENT
!                    ************************
!
     &(NS,G,DT,UA,H,QU,QV,KFROT,YACORIOL,CORIOLIS,SPHERIC,SINLAT,LT,FU,
     & FV,YASMO)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief    COMPUTES SOURCE TERMS FOR MOMENTUM EQUATION (CASE OF FINITE
!!          VOLUMES). ARE CONSIDERED:
!!           - FRICTION TERM.
!!           - CORIOLIS FORCE
!!           - ALL OTHER TERMS ARE COMPUTED BEFORE IN PROSOU_FV
!
!>@history  R. ATA (EDF CHATOU LAB)
!!
!!        CREATION
!!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      CF        THE FRICTION COEFFICIENT
!>@param  [in]      CORIOLIS  CORIOLIS COEFFICIENT
!>@param  [in]      DT        TIME STEP
!>@param  [in]      FU        SOURCE TERMS FOR MOMENTUM (ON X)
!>@param  [in]      FV        SOURCE TERMS FOR MOMENTUM (ON Y)
!>@param  [in]      G         GRAVITY
!>@param  [in]      H         WATER DEPTH AT TN
!>@param  [in]      LT        NUMBER OF TIME STEP
!>@param  [in]      NS        TOTAL NUMBER OF NODES
!>@param  [in]      QU        HU AT TIME TN
!>@param  [in]      QV        HV AT TIME TN
!>@param  [in]      SINLAT    SINUS OF LATITUDE (SPHERICAL COORDINATES)
!>@param  [in]      SPHERIC   IF TRUE : SPHERICAL COORDINATES
!>@param  [in,out]  UA        (H,HU,HV) AT TN+1
!>@param  [in]      YACORIOL  LOGIC: IF YES CONSIDER CORIOLIS FORCE
!>@param  [in]      KFROT     BED FRICTION LAW
!>@param  [in]      YASMO     LOGIC: IF YES CONIDER REMAINING FORCES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_SOUMOM => SOURCE_MOMENT
      USE DECLARATIONS_TELEMAC2D, ONLY: CF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NS,LT,KFROT
      LOGICAL, INTENT(IN)             :: SPHERIC,YACORIOL
      LOGICAL, INTENT(IN)             :: YASMO
      DOUBLE PRECISION, INTENT(IN)    :: G,DT,CORIOLIS
      DOUBLE PRECISION, INTENT(IN)    :: H(NS),QU(NS),QV(NS)
      DOUBLE PRECISION, INTENT(INOUT) :: UA(3,NS)
      TYPE(BIEF_OBJ)  , INTENT(IN)    :: SINLAT,FU,FV

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IS
      DOUBLE PRECISION AKAP,STRIC2,SM1,SM2,GDT,DETER
      DOUBLE PRECISION A,A2SUR4,ASUR2,FOURSUR3,PI,WROT,AUX
!
!-----------------------------------------------------------------------
!
      DO IS =1,NS
!
        IF((H(IS)   .LE.1.D-12).OR.
     &     (UA(1,IS).LE.1.D-12)) THEN
          AKAP=0.D0
        ELSE
!       POISEUILLE FRICTION LAW
          AKAP= DT*3.D-6/(UA(1,IS)**2.D0)
        ENDIF
!
        AKAP=1.D0/(1.D0+AKAP)
        UA(2,IS) = AKAP*UA(2,IS)
        UA(3,IS) = AKAP*UA(3,IS)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
