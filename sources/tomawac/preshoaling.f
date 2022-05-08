!                   ********************
                    SUBROUTINE PRESHOALING
!                   ********************
!
     &(NDIRE,NPOIN2,CX2,CY2,CX2D,CY2D,TMP,DTLOC,JF)
!
!***********************************************************************
! TOMAWAC   V6P3                                   25/06/2012
!***********************************************************************
!
!brief    PREPARES SHOALING
!+
!+        Computes a source term that can be used to take the effect of 
!+        shoaling into account
!+
!
!history  Alexander Breugem (ABR)
!+        27/04/22
!+
!+
!

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TOMAWAC, EX_PREPRO => PREPRO
      USE DECLARATIONS_TOMAWAC, ONLY : IELM2,MESH,SRC_SHOAL
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC, ONLY: KENT
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!


      INTEGER, INTENT(IN)           :: NPOIN2,NDIRE,JF
      TYPE(BIEF_OBJ), INTENT(INOUT) :: CX2,CY2,CX2D,CY2D,TMP
      DOUBLE PRECISION, INTENT(IN)  :: DTLOC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDIRE,IMIN,IMAX,IPOIN2,IPOIN3,IPTFR,ITMP,NPOIN3
      CHARACTER (LEN=16) :: FORMUL

      LOGICAL, SAVE :: DEJA = .FALSE.
      TYPE(BIEF_OBJ), SAVE :: SFFF
!----------------------------------------------------------------------
!
!         ADD SOURCE TERM FOR SHOALING

      NPOIN3 = NPOIN2*NDIRE
      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         CALL BIEF_ALLVEC(1,SFFF   ,'SFFF  ',IELM2 , 1 , 1 ,MESH)
         CALL VECTOR(SFFF,'=','MASBAS          ',IELM2,1.D0,
     &            SFFF,SFFF,SFFF,SFFF,SFFF,SFFF,MESH,.FALSE.,SFFF,
     &            ASSPAR=.TRUE.)
         CALL OS('X=1/Y   ',X=SFFF,Y=SFFF)
      ENDIF

          ! NO SHOALING ON THE BOUNDARIES
      DO IDIRE = 1,NDIRE
        !CALCULATE THE VELOCITY GRADIENT.
        ! TMP IS USED AS A DUMMY
        IMIN = 1+(IDIRE-1)*NPOIN2
        IMAX =    IDIRE   *NPOIN2
        CX2D%R=>CX2%R(IMIN:IMAX)
        CY2D%R=>CY2%R(IMIN:IMAX)
        FORMUL='VGRADP          '
        CALL VECTOR(TMP,'=',FORMUL,CX2D%ELM,-1.D0,
     &           TMP,TMP,TMP,CX2D,CY2D,TMP,MESH,.FALSE.,TMP)
        !THIS PARCOM MIGHT BE SLOW
        IF(NCSIZE.GT.1) CALL PARCOM(TMP,2,MESH)
        CALL OS('X=XY    ',X=TMP,Y=SFFF)
        !abr no boundary term here
        DO IPOIN2 = 1,MESH%NPTFR
           IPTFR = MESH%NBOR%I(IPOIN2)
           TMP%R(IPTFR) = 0.0D0
        ENDDO
        !STORE THE SOURCE TERM
        ITMP = IMIN-1+(JF-1)*NPOIN3
        DO IPOIN2 =1,NPOIN2
           IPOIN3 = IPOIN2 + ITMP
           IF (TMP%R(IPOIN2).GE.0.0D0) THEN
               !SINK TERMS ARE IMPLICIT
               SRC_SHOAL%R(IPOIN3)=1.0D0/(1.0+DTLOC*TMP%R(IPOIN2))
           ELSE
               !SOURCE TERMS ARE EXPLICIT
               SRC_SHOAL%R(IPOIN3)=(1.0-DTLOC*TMP%R(IPOIN2))
           ENDIF
        ENDDO
      ENDDO


!
      END SUBROUTINE