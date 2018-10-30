!                    ********************************
                     SUBROUTINE USER_PRERES_TELEMAC3D
!                    ********************************
     &(LEO)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    USER PREPARES THE VARIABLES WHICH WILL BE WRITTEN TO
!+                THE RESULTS FILE OR TO THE LISTING.
!
!history  J-M HERVOUET (LNH)
!+        30/03/04
!+        V5P7
!+
!
!history  Y. AUDOUIN (LNHE)
!+        22/10/18
!+        V8P1
!+   Creation from PRERES_TELEMAC3D
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LEO            |-->| IF TRUE WRITING IN OUTPUT FILE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_USER_PRERES_TELEMAC3D =>
     &                            USER_PRERES_TELEMAC3D
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN) :: LEO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NODE,N
      DOUBLE PRECISION DELTAZ,ULOG,AUX
!
!-----------------------------------------------------------------------
!
      N=46
      IF(NCSIZE.GT.1) THEN
        NODE=0
        DO I=1,NPOIN2
          IF(MESH2D%KNOLG%I(I).EQ.N) NODE=I
        ENDDO
      ELSE
        NODE=N
      ENDIF
      IF(LT.EQ.NIT.AND.NODE.GT.0) THEN
        IF(NTRAC.GT.0) THEN
          WRITE(LU,*)
     &          '        Z                      U                  ULOG'
          DO I=1,NPLAN
            IF(I.EQ.1) THEN
              DELTAZ=(MESH3D%Z%R(NODE+NPOIN2)-MESH3D%Z%R(NODE))
     &                /2.71828182845D0**2
            ELSE
              DELTAZ=MESH3D%Z%R(NODE+(I-1)*NPOIN2)-MESH3D%Z%R(NODE)
            ENDIF
            AUX=MAX(30.D0*DELTAZ/0.0162D0,1.D0)
            ULOG=(0.0703D0/0.41D0)*LOG(AUX)
            WRITE(LU,*) MESH3D%Z%R(NODE+(I-1)*NPOIN2),
     &                  U%R(NODE+(I-1)*NPOIN2), ULOG
          ENDDO
          WRITE(LU,*) '         Z                  NUT VIT '
          DO I=1,NPLAN
            WRITE(LU,*) MESH3D%Z%R(NODE+(I-1)*NPOIN2),
     &                  VISCVI%ADR(3)%P%R(NODE+(I-1)*NPOIN2)
          ENDDO
          WRITE(LU,*)
     &         '         Z                      C               NU TRAC'
          DO I=1,NPLAN
            WRITE(LU,*) MESH3D%Z%R(NODE+(I-1)*NPOIN2),
     &                  TA%ADR(NTRAC)%P%R(NODE+(I-1)*NPOIN2),
     &                 VISCTA%ADR(NTRAC)%P%ADR(3)%P%R(NODE+(I-1)*NPOIN2)
          ENDDO
        ELSE
          WRITE(LU,*)
     &         '        Z                       U                  ULOG'
          DO I=1,NPLAN
            IF(I.EQ.1) THEN
              DELTAZ=(MESH3D%Z%R(NODE+NPOIN2)-MESH3D%Z%R(NODE))
     &                /2.71828182845D0**2
            ELSE
              DELTAZ=MESH3D%Z%R(NODE+(I-1)*NPOIN2)-MESH3D%Z%R(NODE)
            ENDIF
            AUX=MAX(30.D0*DELTAZ/0.0162D0,1.D0)
            ULOG=(0.0703D0/0.41D0)*LOG(AUX)
            WRITE(LU,*) MESH3D%Z%R(NODE+(I-1)*NPOIN2),
     &                  U%R(NODE+(I-1)*NPOIN2), ULOG
          ENDDO
          WRITE(LU,*) '         Z                  NUT VIT '
          DO I=1,NPLAN
            WRITE(LU,*) MESH3D%Z%R(NODE+(I-1)*NPOIN2),
     &                  VISCVI%ADR(3)%P%R(NODE+(I-1)*NPOIN2)
          ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
