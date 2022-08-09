!                    ********************
                     SUBROUTINE GRADOPSEG
!                    ********************
     &(F,DFDS1,DFDS2,MESH)
!
!***********************************************************************
! BIEF V6P2                                     19/07/2011
!***********************************************************************
! 
!brief    FINDS GRADIENTS OF THE FUNCTION F IN 2D PER SEGMENT,
!+        AND FILTER / LIMIT USING MIN-MOD TYPE APPROACH
!
!history  S.E.BOURBAN (HRW)
!+        10/11/2012
!+        V6P2
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| F              |-->| FUNCTION
!| DFDS1          |<--| GRADIENT LEFT (INODE=1) FOR EACH SEGMENT
!| DFDS2          |<--| GRADIENT RIGHT (INODE=2) FOR EACH SEGMENT
!| MESH           |-->| MESH STRUCTURE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: T12,T13,T14,T15
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ),  INTENT(IN)    :: F
      TYPE(BIEF_OBJ),  INTENT(OUT)   :: DFDS1,DFDS2
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER                 :: IELEM,IP,P1,P2,P3
      DOUBLE PRECISION        :: XP(3),YP(3),FP(3),DETP(3)
      DOUBLE PRECISION        :: DX2,DX3,DY2,DY3,DF2,DF3
      DOUBLE PRECISION        :: LDFDX,LDFDY
      DOUBLE PRECISION        :: MAXD,MIND
      DOUBLE PRECISION        :: XT,YT
      TYPE(BIEF_OBJ), POINTER :: DFDXE,DFDXW,DFDYN,DFDYS
!
!-----------------------------------------------------------------------
!
!     SET POINTERS TO TEMPORARY GRADIENTS
!
      DFDXE => T12
      DFDXW => T13
      DFDYN => T14
      DFDYS => T15
!
!-----------------------------------------------------------------------
!
!     INITIALISE ALL GRADIENT TO ZERO
!
      CALL OS('X=C     ',X=DFDXE,C=0.D0)
      CALL OS('X=C     ',X=DFDXW,C=0.D0)
      CALL OS('X=C     ',X=DFDYN,C=0.D0)
      CALL OS('X=C     ',X=DFDYS,C=0.D0)
!
      CALL OS('X=C     ',X=DFDX,C=0.D0)
      CALL OS('X=C     ',X=DFDY,C=0.D0)
!
!-----------------------------------------------------------------------
!
!     LOOP THROUGH ELEMENTS, AND UPDATE OF TEMPRARY GRADIENTS AT NODES
!
      DO IELEM = 1,MESH%NELEM
!        Find gradient of F on element IELEM
         DO IP = 1,3
            P1 = MESH%IKLE%I(IELEM+(IP-1)*MESH%NELEM)
            XP(IP) = MESH%X%R(P1)
            YP(IP) = MESH%Y%R(P1)
            FP(IP) = F%R(P1)
         END DO
         DX2 = XP(2)-XP(1)
         DX3 = XP(3)-XP(1)
         DY2 = YP(2)-YP(1)
         DY3 = YP(3)-YP(1)
         DF2 = FP(2)-FP(1)
         DF3 = FP(3)-FP(1)
         LDFDX = (DF2*DY3-DY2*DF3)/(DX2*DY3-DY2*DX3)
         LDFDY = (DX2*DF3-DF2*DX3)/(DX2*DY3-DY2*DX3)
!        Visit each node in turn, and see if IELEM is 
!        just N/S/E/W of it 
         DO IP = 1,3
            P1 = MESH%IKLE%I(IELEM+(IP-1)*MESH%NELEM)
            ! Is (X+eps,Y) in IELEM?
            XT = XP(IP) + 0.1*min(abs(DX2),abs(DX3))
            YT = YP(IP)
            DETP(1) = (XT-XP(1))*(YP(2)-YP(1)) - 
     &                (XP(2)-XP(1))*(YT-YP(1))
            DETP(2) = (XT-XP(2))*(YP(3)-YP(2)) - 
     &                (XP(3)-XP(2))*(YT-YP(2))
            DETP(3) = (XT-XP(3))*(YP(1)-YP(3)) - 
     &                (XP(1)-XP(3))*(YT-YP(3))
            IF (DETP(1).LE.0.D0 .AND. DETP(2).LE.0.D0 
     *                          .AND. DETP(3).LE.0.D0) THEN
               DFDXE%R(P1) = LDFDX
            END IF
!     
            ! Is (X-eps,Y) in IELEM?
            XT = XP(IP) - 0.1*min(abs(DX2),abs(DX3))
            YT = YP(IP)
            DETP(1) = (XT-XP(1))*(YP(2)-YP(1)) - 
     &                (XP(2)-XP(1))*(YT-YP(1))
            DETP(2) = (XT-XP(2))*(YP(3)-YP(2)) - 
     &                (XP(3)-XP(2))*(YT-YP(2))
            DETP(3) = (XT-XP(3))*(YP(1)-YP(3)) - 
     &                (XP(1)-XP(3))*(YT-YP(3))
            IF (DETP(1).LE.0.D0 .AND. DETP(2).LE.0.D0 
     *                          .AND. DETP(3).LE.0.D0) THEN
               DFDXW%R(P1) = LDFDX
            END IF
!
            ! Is (X,Y+eps) in IELEM?
            XT = XP(IP)
            YT = YP(IP) + 0.1*MIN(abs(DY2),abs(DY3))
            DETP(1) = (XT-XP(1))*(YP(2)-YP(1)) - 
     &                (XP(2)-XP(1))*(YT-YP(1))
            DETP(2) = (XT-XP(2))*(YP(3)-YP(2)) - 
     &                (XP(3)-XP(2))*(YT-YP(2))
            DETP(3) = (XT-XP(3))*(YP(1)-YP(3)) - 
     &                (XP(1)-XP(3))*(YT-YP(3))
            IF (DETP(1).LE.0.D0 .AND. DETP(2).LE.0.D0 
     *                          .AND. DETP(3).LE.0.D0) THEN
               DFDYN%R(P1) = LDFDY
            END IF
!
            ! Is (X,Y-eps) in IELEM?
            XT = XP(IP)
            YT = YP(IP) - 0.1*MIN(abs(DY2),abs(DY3))
            DETP(1) = (XT-XP(1))*(YP(2)-YP(1)) - 
     &                (XP(2)-XP(1))*(YT-YP(1))
            DETP(2) = (XT-XP(2))*(YP(3)-YP(2)) - 
     &                (XP(3)-XP(2))*(YT-YP(2))
            DETP(3) = (XT-XP(3))*(YP(1)-YP(3)) - 
     &                (XP(1)-XP(3))*(YT-YP(3))
            IF (DETP(1).LE.0.D0 .AND. DETP(2).LE.0.D0 
     *                          .AND. DETP(3).LE.0.D0) THEN
               DFDYS%R(P1) = LDFDY
            END IF
         END DO                 ! IP = 1,3
      END DO                    ! IELEM = 1,NELEM
!-----------------------------------------------------------------------
! Need to gather the contribution from different 
! subdomains if in parallel, 
! then apply the minmod limiter.
!-----------------------------------------------------------------------
      IF (NCSIZE .GT. 1) THEN
!     Take maximum absolute value across all partitions
!     (Should only be nonzero on one partition, or possibly
!      identical in two adjacent partitions)
         CALL PARCOM(DFDXE,1,MESH)
         CALL PARCOM(DFDXW,1,MESH)
         CALL PARCOM(DFDYN,1,MESH)
         CALL PARCOM(DFDYS,1,MESH)
      END IF                    ! NCSIZE > 1
!-----------------------------------------------------------------------
! Finally, apply the min-mod limiter to each component of the gradient          
!-----------------------------------------------------------------------
      DO IP = 1,MESH%NPOIN
         IF (DFDXE%R(IP)*DFDXW%R(IP).LE.0.D0) THEN
            DFDX%R(IP) = 0.D0
         ELSE
            IF (DFDXE%R(IP).GT.0.D0) THEN
               DFDX%R(IP) = MIN(DFDXE%R(IP),DFDXW%R(IP))
            ELSE
               DFDX%R(IP) = MAX(DFDXE%R(IP),DFDXW%R(IP))
            END IF 
         END IF
         IF (DFDYN%R(IP)*DFDYS%R(IP).LE.0.D0) THEN
            DFDY%R(IP) = 0.D0
         ELSE
            IF (DFDYN%R(IP).GT.0.D0) THEN
               DFDY%R(IP) = MIN(DFDYN%R(IP),DFDYS%R(IP))
            ELSE
               DFDY%R(IP) = MAX(DFDYN%R(IP),DFDYS%R(IP))
            END IF 
         END IF
!-----------------------------------------------------------------------
      END DO                    ! IP = 1,MESH%NPOIN
!
!-----------------------------------------------------------------------
! 
      RETURN
      END
