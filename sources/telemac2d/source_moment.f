!                    ************************
                     SUBROUTINE SOURCE_MOMENT
!                    ************************
!
     &(NS,G,DT,UA,H,QU,QV,KFROT,CFN,YACORIOL,CORIOLIS,
     & SPHERIC,SINLAT,LT,FU,FV,YASMO)
!
!***********************************************************************
! TELEMAC2D   V7P3
!***********************************************************************
!
!brief    COMPUTES SOURCE TERMS FOR MOMENTUM EQUATION (CASE OF FINITE
!         VOLUMES). ARE CONSIDERED:
!           - FRICTION TERM.
!           - CORIOLIS FORCE
!           - ALL OTHER TERMS ARE COMPUTED BEFORE IN PROSOU_FV
!
!history  R. ATA (EDF CHATOU LAB)
!+
!+        CREATION
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CF             |-->| THE FRICTION COEFFICIENT
!| CORIOLIS       |-->| CORIOLIS COEFFICIENT
!| DT             |-->| TIME STEP
!|  FU,FV         |-->|  SOURCE TERMS FOR MOMENTUM (ON X AND Y)
!| G              |-->| GRAVITY
!| H              |-->| WATER DEPTH AT TN
!| LT             |-->| NUMBER OF TIME STEP
!| NS             |-->| TOTAL NUMBER OF NODES
!| QU             |-->| HU AT TIME TN
!| QV             |-->| HV AT TIME TN
!| SINLAT         |-->| SINUS OF LATITUDE (SPHERICAL COORDINATES)
!| SPHERIC        |-->| IF TRUE : SPHERICAL COORDINATES
!| UA             |<->| (H,HU,HV) AT TN+1
!| YACORIOL       |-->| LOGIC: IF YES CONSIDER CORIOLIS FORCE
!| KFROT          |-->| BED FRICTION LAW
!| YASMO          |-->| LOGIC: IF YES CONIDER REMAINING FORCES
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
      DOUBLE PRECISION, INTENT(IN)    :: CFN(NS)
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
      SM1  = 0.D0
      SM2  = 0.D0
      A    = 0.D0
      AKAP = 1.D0
!
      IF(YACORIOL)THEN
        A  = CORIOLIS*DT
        PI = 4.D0 * ATAN(1.D0)
        IF(SPHERIC)THEN
          WROT = 2.D0*PI/86164.D0
          A    = 2.D0*WROT*DT
          IF(LT.EQ.1) THEN
            WRITE(LU,12)
          ENDIF
12        FORMAT(1X,'SOURCE_MOMENT : IN SPHERICAL COORDINATES, THE ',/,
     &           1X,'    CORIOLIS  PARAMETER DEPENDS ON THE LATITUDE',/,
     &           1X,'    THE KEY WORD ''CORIOLIS COEFFICIENT''',/,
     &           1X,'    IS CONSEQUENTLY IGNORED.')

        ENDIF
      ENDIF
      A2SUR4    = 0.25D0*(A**2)
      ASUR2     = 0.5D0 *A
      GDT       = G*DT
      FOURSUR3  = 4.D0/3.D0
      DO IS =1,NS
!       INITIALIZE SM1 AND SM2
        SM1 = UA(2,IS)
        SM2 = UA(3,IS)
!
!       1-  FRICTION
        AKAP = 1.D0 + CF%R(IS)*DT*SQRT(QU(IS)**2+QV(IS)**2)/
     &         (2*H(IS)*UA(1,IS))
!
!        IF(KFROT.EQ.3.OR.KFROT.EQ.4.OR.KFROT.EQ.2)THEN
!!         IF(H(IS).LE.1.D-12.OR.UA(1,IS).LE.1.D-12)  THEN
!          IF((H(IS)   .LE.1.D-12).OR.
!     &       (UA(1,IS).LE.1.D-12).OR.
!     &       (CF(IS)  .LE.1.D-12)    ) THEN
!            AKAP=1.D0
!          ELSE
!            STRIC2 = CF(IS)**2
!            IF(KFROT.EQ.4) STRIC2 = 1.D0/STRIC2 !Manning
!            IF(KFROT.EQ.2) THEN !Chezy
!              AKAP=1.D0+ GDT*SQRT(QU(IS)**2+QV(IS)**2)/
!     &                 (STRIC2*H(IS)*UA(1,IS))
!            ELSE !Manning-Strickler
!              AKAP=1.D0+ GDT*SQRT(QU(IS)**2+QV(IS)**2)/
!     &                 (STRIC2*H(IS)*UA(1,IS)**(FOURSUR3))
!            ENDIF
!          ENDIF
!        ELSEIF(KFROT.EQ.5) THEN !Nikuradse
!          AUX = MAX(1.001D0,UA(1,IS)*11.036D0/CF(IS))
!          AKAP = 1.D0 + DT*SQRT(QU(IS)**2+QV(IS)**2)/
!     &           (H(IS)*UA(1,IS)*(LOG(AUX)/KARMAN)**2)
!        ELSEIF(KFROT.EQ.1) THEN !Haaland
!          AUX = MAX(SQRT(UA(2,IS)**2+UA(3,IS)**2)/UA(1,IS),1.D-6)
!!                       1.D-6 LAMINAR VISCOSITY OF WATER
!          AUX = (6.9D0*1.D-6/4.D0  /UA(1,IS)/AUX)**3
!     &          + (CF(IS)/14.8D0/UA(1,IS))**3.33
!          AUX = MIN(1.D0-1.D-6,AUX)
!          AUX   = -0.6D0*LOG(AUX)/LOG(10.D0)
!          AUX   = 0.25D0 / AUX**2
!          AKAP = 1.D0 + AUX*DT*SQRT(QU(IS)**2+QV(IS)**2)/
!     &           (H(IS)*UA(1,IS))
!        ELSEIF(KFROT.EQ.0) THEN
!          AKAP = 1.D0
!        ELSE
!          WRITE(LU,25)
!25        FORMAT(1X,'FRICTION LAW NOT TAKEN INTO ACCOUNT ')
!          CALL PLANTE(1)
!          STOP
!        ENDIF
!
!       2- CORIOLIS
!
        IF(YACORIOL)THEN
          IF(SPHERIC)THEN
            SM1 = UA(2,IS) + A*SINLAT%R(IS)*QV(IS)
            SM2 = UA(3,IS) - A*SINLAT%R(IS)*QU(IS)
          ELSE
            SM1 = UA(2,IS) + A*QV(IS)
            SM2 = UA(3,IS) - A*QU(IS)
          ENDIF
        ENDIF
!
!       3- REMAINNING FORCES
!
!       warning: not consistant with semi implicit in time
!                to adapt if not satisfactory
        IF(YASMO)THEN
          SM1 = SM1 + 0.5D0*DT*(H(IS)+UA(1,IS))*FU%R(IS)
          SM2 = SM2 + 0.5D0*DT*(H(IS)+UA(1,IS))*FV%R(IS)
        ENDIF
!
!       DETERMINANT OF THE CRAMER SYSTEM
!
        DETER= A2SUR4+AKAP**2
!
!       FINAL VALUES OF HU AND HV
!
        UA(2,IS)= (AKAP*SM1 + ASUR2*SM2)/DETER
        UA(3,IS)= (AKAP*SM2 - ASUR2*SM1)/DETER
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
