!> @brief SAME AS DOTS BUT TAKING PARALLELISM INTO ACCOUNT.
!!        SCALAR PRODUCT OF TWO OBJECTS, WHICH CAN BE:
!!        TWO VECTORS STRUCTURES, OR
!!        TWO VECTOR BLOCKS STRUCTURES OF IDENTICAL NUMBER AND
!!        CHARACTERISTICS.
!!
!! @warning IF THE VECTORS HAVE A SECOND DIMENSION, IT IS IGNORED
!!          FOR THE TIME BEING
!!
!! @param[in]     MESH MESH STRUCTURE
!! @param[in]     X    BIEF_OBJ STRUCTURE (MAY BE A BLOCK)
!! @param[in]     Y    BIEF_OBJ STRUCTURE (MAY BE A BLOCK)
      DOUBLE PRECISION FUNCTION P_DOTS
     &( X , Y , MESH )
!
      USE BIEF, EX_P_DOTS => P_DOTS
      USE DECLARATIONS_TELEMAC, ONLY : MODASS
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM, P_DSUMERR
      IMPLICIT NONE
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      TYPE(BIEF_OBJ), INTENT(IN)  :: X,Y
!
!!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER NPX,IBL,TYPX
      DOUBLE PRECISION PAIR(2),P_ERR
!
!-----------------------------------------------------------------------
!
      TYPX = X%TYPE
!
!-----------------------------------------------------------------------
!
!  CASE WHERE THE STRUCTURES ARE BLOCKS
!
      PAIR=0.D0
      IF(TYPX.EQ.4) THEN
!
        P_DOTS = 0.D0
        P_ERR = 0.D0
!
        IF(NCSIZE.LE.1.OR.NPTIR.EQ.0) THEN
          IF (MODASS .EQ. 1) THEN
            DO IBL = 1 , X%N
              P_DOTS=P_DOTS+DOT(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                                          Y%ADR(IBL)%P%R)
            ENDDO
          ELSEIF (MODASS .EQ. 3) THEN
            DO IBL = 1 , X%N
              P_DOTS=P_DOTS+DOT_COMP(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                                          Y%ADR(IBL)%P%R)
            ENDDO
          ENDIF

        ELSE
          IF (MODASS .EQ. 1) THEN
            DO IBL = 1 , X%N
              P_DOTS=P_DOTS+P_DOT(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                                            Y%ADR(IBL)%P%R,
     &                                            MESH%IFAC%I)
            ENDDO
          ELSEIF (MODASS .EQ. 3) THEN
            DO IBL = 1 , X%N
              CALL P_DOTPAIR(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                                   Y%ADR(IBL)%P%R,
     &                             MESH%IFAC%I,PAIR)
              P_DOTS=P_DOTS+PAIR(1)
              P_ERR=PAIR(2)
            ENDDO
          ENDIF
        ENDIF
!
!-----------------------------------------------------------------------
!
!  CASE WHERE THE STRUCTURES ARE NOT BLOCKS
!  (ASSUMES THAT Y HAS THE SAME TYPE AS X)
!
      ELSEIF(TYPX.EQ.2) THEN
!
        NPX = X%DIM1
!
        IF(Y%DIM1.NE.NPX) THEN
          WRITE(LU,60) X%NAME,X%TYPE
          WRITE(LU,61) Y%NAME,Y%TYPE
          WRITE(LU,62) X%DIM1,Y%DIM1
62        FORMAT(1X,'DIFFERENT SIZES: ',1I6,' AND ',1I6)
          CALL PLANTE(1)
          STOP
        ENDIF
!
        IF (MODASS .EQ. 1) THEN
          IF(NCSIZE.LE.1.OR.NPTIR.EQ.0) THEN
            P_DOTS=DOT(NPX,X%R,Y%R)
          ELSE
            P_DOTS=P_DOT(NPX,X%R,Y%R,MESH%IFAC%I)
          ENDIF
        ELSEIF (MODASS .EQ. 3) THEN
          IF(NCSIZE.LE.1.OR.NPTIR.EQ.0) THEN
            P_DOTS=DOT_COMP(NPX,X%R,Y%R)
          ELSE
            CALL P_DOTPAIR(NPX,X%R,Y%R,MESH%IFAC%I,PAIR)
            P_DOTS=PAIR(1)
            P_ERR=PAIR(2)
          ENDIF
        ENDIF

!
!-----------------------------------------------------------------------
!
!  ERROR
!
      ELSE
!
        WRITE(LU,60) X%NAME,X%TYPE
        WRITE(LU,61) Y%NAME,Y%TYPE
        WRITE(LU,63)
60      FORMAT(1X,'P_DOTS (BIEF) : NAME OF X : ',A6,'  TYPE : ',1I6)
61      FORMAT(1X,'                NAME OF Y : ',A6,'  TYPE : ',1I6)
63      FORMAT(1X,'                NOT IMPLEMENTED')
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
! FINAL SUM ON ALL THE SUB-DOMAINS
!
      IF (MODASS .EQ. 1) THEN
        IF(NCSIZE.GT.1) P_DOTS = P_SUM(P_DOTS)
      ELSEIF (MODASS .EQ. 3) THEN
        IF(NCSIZE.GT.1) P_DOTS = P_DSUMERR(PAIR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

