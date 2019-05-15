!                       *******************
                        SUBROUTINE FILL_LIM
!                       *******************
!
     & (NPTFR,NPTFRX,NTRAC,LIHBOR,LIUBOR,LIVBOR,LITBOR,
     &  HBOR,UBOR,VBOR,CHBORD,TBOR,ATBOR,BTBOR)
!
!***********************************************************************
! PROGICIEL : STBTEL  V5.2                 J-M JANIN   (LNH) 30 87 72 84
! ORIGINE   : TELEMAC
!***********************************************************************
!
!     FUNCTION  :  FILLS THE BOUNDARY CONDITIONS ARRAYS BASED ON THE
!                  COARSER MESH INFORMATION
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .________________.____.______________________________________________
! |      NOM       |MODE|                   ROLE
! |________________|____|______________________________________________
! | HBOR           | <->| PRESCRIBED DEPTH
! | LIHBOR         | -->| TYPE OF BOUNDARY CONDITIONS ON DEPTH
! | LITBOR         | -->| TYPE OF BOUNDARY CONDITIONS ON TRACERS
! | LIUBOR         | -->| TYPE OF BOUNDARY CONDITIONS ON VELOCITY
! |________________|____|______________________________________________
! MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)
!----------------------------------------------------------------------
! APPELE PAR : STBTEL
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

      INTEGER, INTENT(IN)    :: NPTFR,NPTFRX,NTRAC
      INTEGER,INTENT(INOUT) :: LIHBOR(NPTFRX),LIUBOR(NPTFRX)
      INTEGER,INTENT(INOUT) :: LIVBOR(NPTFRX)
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: LITBOR
      DOUBLE PRECISION, INTENT(INOUT) :: UBOR(NPTFRX,2),VBOR(NPTFRX,2)
      DOUBLE PRECISION, INTENT(INOUT) :: HBOR(NPTFRX)
      DOUBLE PRECISION, INTENT(INOUT) :: CHBORD(NPTFRX)
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: TBOR, ATBOR, BTBOR
!
      INTEGER I, P1, P2
      INTEGER VAL_P1, VAL_P2, IDX
!
      DO I=NPTFR,1,-1
!
        LIHBOR(2*I-1)=LIHBOR(I)
        LIUBOR(2*I-1)=LIUBOR(I)
        LIVBOR(2*I-1)=LIVBOR(I)
!
        CHBORD(2*I-1)=CHBORD(I)
        HBOR(2*I-1)=HBOR(I)
        UBOR(2*I-1,1)=UBOR(I,1)
        VBOR(2*I-1,1)=VBOR(I,1)
        UBOR(2*I-1,2)=UBOR(I,2)
        VBOR(2*I-1,2)=VBOR(I,2)
!
        CHBORD(2*I)=CHBORD(I)
        HBOR(2*I)=HBOR(I)
        UBOR(2*I,1)=UBOR(I,1)
        VBOR(2*I,1)=VBOR(I,1)
        UBOR(2*I,2)=UBOR(I,2)
        VBOR(2*I,2)=VBOR(I,2)
!
        IF(NTRAC.GT.0) THEN
          LITBOR%ADR(1)%P%I(2*I-1)=LITBOR%ADR(1)%P%I(I)
!
          TBOR%ADR(1)%P%R(2*I-1)=TBOR%ADR(1)%P%R(I)
          ATBOR%ADR(1)%P%R(2*I-1)=ATBOR%ADR(1)%P%R(I)
          BTBOR%ADR(1)%P%R(2*I-1)=BTBOR%ADR(1)%P%R(I)
!
          TBOR%ADR(1)%P%R(2*I)=TBOR%ADR(1)%P%R(I)
          ATBOR%ADR(1)%P%R(2*I)=ATBOR%ADR(1)%P%R(I)
          BTBOR%ADR(1)%P%R(2*I)=BTBOR%ADR(1)%P%R(I)
        ENDIF
!
      ENDDO
!
      DO I=1,NPTFR

        P1 = 2*I-1
        P2 = 2*I+1
        IF(I.EQ.NPTFR) THEN
          P2 = 1
        ENDIF
!
        VAL_P1 = LIHBOR(P1)*1000 +
     &           LIUBOR(P1)*100  +
     &           LIVBOR(P1)*10
        IF(NTRAC.GT.0) THEN
          VAL_P1 = VAL_P1 + LITBOR%ADR(1)%P%I(P1)*1
        ENDIF

        VAL_P2 = LIHBOR(P2)*1000 +
     &           LIUBOR(P2)*100  +
     &           LIVBOR(P2)*10
        IF(NTRAC.GT.0) THEN
          VAL_P2 = VAL_P2 + LITBOR%ADR(1)%P%I(P2)*1
        ENDIF

        ! If same type on each point apply the same type
        IF (VAL_P1.EQ.VAL_P2) THEN
          IDX = P1
        ! If one of the points is a solid point taking that one
        ELSE IF(LIHBOR(P1).EQ.2) THEN
          IDX = P1
        ELSEIF(LIHBOR(P2).EQ.2) THEN
          IDX = P2
        ! Otherwise taking the smallest one
        ELSEIF(VAL_P1.LT.VAL_P2) THEN
          IDX = P1
        ELSE
          IDX = P2
        ENDIF

        LIHBOR(2*I)=LIHBOR(IDX)
        LIUBOR(2*I)=LIUBOR(IDX)
        LIVBOR(2*I)=LIVBOR(IDX)
!
        IF(NTRAC.GT.0) THEN
          LITBOR%ADR(1)%P%I(2*I)=LITBOR%ADR(1)%P%I(IDX)
        ENDIF
!
      ENDDO
!
      END SUBROUTINE
