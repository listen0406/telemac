!                   ********************************
                    DOUBLE PRECISION FUNCTION P_DOTS
!                   ********************************
!
     &( X , Y , MESH )
!
!***********************************************************************
! BIEF   V7P1
!***********************************************************************
!
!brief    SAME AS DOTS BUT TAKING PARALLELISM INTO ACCOUNT.
!+
!+            SCALAR PRODUCT OF TWO OBJECTS, WHICH CAN BE:
!+
!+            TWO VECTORS STRUCTURES, OR
!+
!+            TWO VECTOR BLOCKS STRUCTURES OF IDENTICAL NUMBER AND
!+                CHARACTERISTICS.
!
!warning  IF THE VECTORS HAVE A SECOND DIMENSION, IT IS IGNORED
!+            FOR THE TIME BEING
!
!history  J-M HERVOUET (LNH)
!+        24/04/97
!+        V5P1
!+   AFTER REINHARD HINKELMANN (HANNOVER UNI.)
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        10/06/2015
!+        V7P1
!+   Moving from double precisiion FAC to integer IFAC.
!

!history  R.NHEILI (Univerte de Perpignan, DALI)
!+        24/02/2016
!+        V7P3
!+      ADD MODASS=3
!
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MESH           |-->| MESH STRUCTURE
!| X              |-->| BIEF_OBJ STRUCTURE (MAY BE A BLOCK)
!| Y              |-->| BIEF_OBJ STRUCTURE (MAY BE A BLOCK)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE LIBEFT
      USE BIEF, EX_P_DOTS => P_DOTS
      USE DECLARATIONS_TELEMAC, ONLY : MODASS
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM, P_DSUMERR, P_DSUMERRBIS
      IMPLICIT NONE
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      TYPE(BIEF_OBJ), INTENT(IN)  :: X,Y
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
      INTEGER NPX,IBL,TYPX
      DOUBLE PRECISION PAIR(2),P_ERR
      DOUBLE PRECISION PAIRBIS(2), ACCERR
!
!-----------------------------------------------------------------------
!
      TYPX = X%TYPE
!
!-----------------------------------------------------------------------
!
!
! Algo original :
! Il y a 8 cas :
!   4 cas AVEC structure par block
!     séquentiel :
!       - non compensé             : dot
!       - compensé                 : dot_comp
!     parallèle prit en compte
!       - non compensé             : p_dot
!       - compensé                 : p_dotpair
!
!   4 cas SANS structure par block
!     non compensé :
!       - séquentiel               : dot
!       - parallèle prit en compte : p_dot
!     compensé :
!       - séquentiel               : dot_comp
!       - parallèle prit en compte : p_dotpair
!
!
! Nouvel algo :
! Il y a 8 cas :
!   4 cas AVEC structure par block
!     non compensé :
!       - séquentiel               : dot
!       - parallèle prit en compte : p_dot
!     compensé :
!       - séquentiel               : dot_comp
!       - parallèle prit en compte : p_dotpair
!
!   4 cas SANS structure par block
!     non compensé :
!       - séquentiel               : dot
!       - parallèle prit en compte : p_dot
!     compensé :
!       - séquentiel               : dot_comp
!       - parallèle prit en compte : p_dotpair
!
!
!
      PAIR=0.D0
      PAIRBIS=0.D0
      P_ERR = 0.D0
      ACCERR = 0.D0
!
!  CASE WHERE THE STRUCTURES ARE BLOCKS
      IF(TYPX.EQ.4) THEN
!
        P_DOTS = 0.D0
        IF (MODASS .EQ. 1) THEN
          IF(NCSIZE.LE.1.OR.NPTIR.EQ.0) THEN
            DO IBL = 1 , X%N
              CALL DOT_L(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                   Y%ADR(IBL)%P%R,PAIRBIS)
              CALL twoSum_d(P_DOTS,PAIRBIS(1),P_DOTS,P_ERR)
              ACCERR = ACCERR + (P_ERR + PAIRBIS(2))
            ENDDO
            PAIRBIS(1)=P_DOTS
            PAIRBIS(2)=ACCERR
          ELSE
            DO IBL = 1 , X%N
              CALL P_DOT_L(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                   Y%ADR(IBL)%P%R,
     &                   MESH%IFAC%I,PAIRBIS)
              CALL twoSum_d(P_DOTS,PAIRBIS(1),P_DOTS,P_ERR)
              ACCERR = ACCERR + (P_ERR + PAIRBIS(2))
            ENDDO
            PAIRBIS(1)=P_DOTS
            PAIRBIS(2)=ACCERR
          ENDIF
        ELSEIF (MODASS .EQ. 3) THEN
          IF(NCSIZE.LE.1.OR.NPTIR.EQ.0) THEN
            DO IBL = 1 , X%N
              P_DOTS=P_DOTS+DOT_COMP(X%ADR(IBL)%P%DIM1,X%ADR(IBL)%P%R,
     &                                          Y%ADR(IBL)%P%R)
            ENDDO
          ELSE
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
            CALL DOT_L(NPX,X%R,Y%R,PAIRBIS)
          ELSE
            CALL P_DOT_L(NPX,X%R,Y%R,MESH%IFAC%I,PAIRBIS)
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
        IF(NCSIZE>1) THEN 
          P_DOTS = P_DSUMERRBIS(PAIRBIS)
        ELSE
          ! write(*,*) "PAIRBIS(1)",PAIRBIS(1),"PAIRBIS(2)",PAIRBIS(2)
          P_DOTS = PAIRBIS(1)+PAIRBIS(2)
        ENDIF
      ELSEIF (MODASS .EQ. 3) THEN
        IF(NCSIZE.GT.1) P_DOTS = P_DSUMERR(PAIR)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

