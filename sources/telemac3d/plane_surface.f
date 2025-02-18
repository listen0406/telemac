!                   ************************
                    SUBROUTINE PLANE_SURFACE
!                   ************************
!
     &(IPSUR,Z,NPOIN2,NPLAN,SIGMAG,OPTBAN)
!
!***********************************************************************
! TELEMAC3D   V9P0
!***********************************************************************
!
!brief    FOR EVERY 2D POINT, FINDS THE FIRST PLANE (FROM TOP) WITH NO
!+                NORMAL HEIGHT BELOW, I.E. DELTA(Z) EQUAL TO ZERO.
!+                IF NO PROBLEM IPSUR=NPLAN+1
!+
!+            IF TIDAL FLAT IPSUR=2, SO PLANE IPSUR-1
!+                ALWAYS EXISTS AND HAS THE LAST FREE POINT, UNLESS
!+                THERE IS NO DEPTH.
!
!history  C.-T. PHAM (LNHE)
!+        09/02/17
!+        V9P0
!+   Creation from PLANE_BOTTOM subroutine
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IPSUR          |<->| PLANE NUMBER OF FIRST CRUSHED PLANE
!|                |   | (NPLAN+1 IF NONE)
!| NPLAN          |-->| NUMBER OF HORIZONTAL PLANES
!| NPOIN2         |-->| NUMBER OF 2D POINTS
!| OPTBAN         |-->| OPTION FOR TIDAL FLATS, IF 1, FREE SURFACE
!|                |   | MODIFIED AND PIECE-WISE LINEAR
!| SIGMAG         |-->| LOGICAL FOR GENERALISED SIGMA TRANSFORMATION
!| Z              |-->| ELEVATION OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NPOIN2,NPLAN,OPTBAN
      INTEGER, INTENT(INOUT)       :: IPSUR(NPOIN2)
      DOUBLE PRECISION, INTENT(IN) :: Z(NPOIN2,NPLAN)
      LOGICAL, INTENT(IN)          :: SIGMAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN2,IPLAN
!
      DOUBLE PRECISION, PARAMETER :: CHOUIA = 1.D-4
!
!-----------------------------------------------------------------------
!
      IF(SIGMAG.OR.OPTBAN.EQ.1) THEN
        DO IPOIN2=1,NPOIN2
          IPSUR(IPOIN2)=NPLAN+1
          IF(Z(IPOIN2,NPLAN)-Z(IPOIN2,NPLAN-1).LT.CHOUIA) THEN
            IPSUR(IPOIN2)=NPLAN
          ENDIF
          DO IPLAN=NPLAN-1,2,-1
            IF(Z(IPOIN2,IPLAN)-Z(IPOIN2,IPLAN-1).LT.CHOUIA.AND.
     &         Z(IPOIN2,IPLAN+1)-Z(IPOIN2,IPLAN).LT.CHOUIA) THEN
              IPSUR(IPOIN2)=IPLAN
            ELSE
              EXIT
            ENDIF
          ENDDO
        ENDDO
      ELSE
        DO IPOIN2=1,NPOIN2
          IPSUR(IPOIN2)=NPLAN+1
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
