!                       *****************
                        SUBROUTINE SURCON
!                       *****************
!
     &(X,Y,IKLE,IPO,NBOR,NPTFR,NCOLOR,IFABOR,COLOR)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Splitting over-constrained triangles
!
!history  J.C. GALLAND (LNH)
!+        19/04/91
!+        V5P2
!+   Creation of the subroutine.
!
!history  J-M JANIN (LNH)
!+        19/02/93
!+        V5P2
!+   Modifications.
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y       |<--| NODE COORDINATES
!| IKLE      |<->| CONNECTIVITY
!| TRAV1     |<->| WORKING ARRAY
!| NBOR      |-->| BOUNDARY NODE NUMBER
!| NPTFR     |-->| ARRAY OF BOUNDARY NODES
!| NCOLOR    |<--| ARRAY OF NODE COLOURS
!| IFABOR    |<->| ARRAY OF NEIGHBOURING ELEMENTS FOR EACH SIDE
!| MESH      |-->| MESH
!| NDP       |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN     |-->| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM     |-->| TOTAL NUMBER OF ELEMENTS IN THE MESH
!| NPMAX     |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|           |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX    |-->| ACTUAL SIZE OF THE ELEMENT6BASED ARRAYS
!|           |   | (NELMAX = NELEM + 0.2*NELEM)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,NPOIN,NELMAX,NPMAX
      USE INTERFACE_STBTEL, EX_SURCON => SURCON
      IMPLICIT NONE
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*) , Y(*)
      INTEGER, INTENT(INOUT) :: NBOR(*) , IKLE(NELMAX,4) , NCOLOR(*)
      INTEGER, INTENT(INOUT) :: IFABOR(NELMAX,*) , IPO(*)
      LOGICAL, INTENT(INOUT) :: COLOR
      INTEGER, INTENT(IN) :: NPTFR
!
      INTEGER NPOIN2 , NELEM2
      INTEGER ITEST , IELEM , KELEM , ISWAP , KSWAP
      INTEGER I , J , K
      INTEGER :: IP(3) , KP , ISUI(3)
!
      PARAMETER ( ISUI = (/ 2 , 3 , 1 /) )
!
!=======================================================================
!
      WRITE(LU,4050)
!
      NPOIN2 = NPOIN
      NELEM2 = NELEM
      ITEST  = 0
!
!=======================================================================
!     LOOKING FOR OVER-CONSTRAINED TRIANGLES
!=======================================================================
!
      DO K = 1 , NPMAX
        IPO(K) = 0
      ENDDO
!
      DO K = 1 , NPTFR
        IPO(NBOR(K)) = 1
      ENDDO

      DO K = 1 , NELEM
        IF (IPO(IKLE(K,1))+IPO(IKLE(K,2))+IPO(IKLE(K,3)).EQ.3) THEN
!
!     SPLIT TRIANGLE IN 3 OTHERS IF OVER-CONSTRAINED
!
          ITEST  = ITEST + 1
          IF (ITEST.GT.INT(0.1*NELMAX)) THEN
            WRITE(LU,4000) INT(0.1*NELMAX)
            CALL PLANTE(1)
            STOP
          ENDIF
!
          WRITE(LU,4070) X(IKLE(K,1)),Y(IKLE(K,1)),
     &       X(IKLE(K,2)),Y(IKLE(K,2)),X(IKLE(K,3)),Y(IKLE(K,3))
!
          CALL DECOUP (K,X,Y,IKLE,NCOLOR,IFABOR,
     &                 NELEM2,NPOIN2,COLOR)
!
        ENDIF
      ENDDO !K
!
!=======================================================================
!     UPDATE OF NPOIN AND NELEM
!=======================================================================
!
      NPOIN = NPOIN2
      NELEM = NELEM2
!
!=======================================================================
!     SWAP BOUNDARY SEGMENTS THAT HAVE 2 BOUNDARY NODES DE BORD BUT ARE
!     NOT BOUNDARY SEGMENT
!
!     NOTE : IFABOR IS NOT MODIFIED IN WHAT FOLLOWS BECAUSE
!            THE ARRAY WILL NOT BE USED ANYMORE
!=======================================================================
!
      ISWAP = 0
      KSWAP = 0
      DO IELEM = 1,NELEM
        IP(1) = IKLE(IELEM,1)
        IP(2) = IKLE(IELEM,2)
        IP(3) = IKLE(IELEM,3)
        DO I = 1,3
          J = ISUI(I)
          IF(IFABOR(IELEM,I).GT.0.AND.IPO(IP(I))+IPO(IP(J)).EQ.2) THEN
            KELEM = IFABOR(IELEM,I)
!
!     WE CAN BE SURE AT THIS POINT THAT ALL TRIANGLES INCLUDE AT LEAT
!     ONE INTERNAL NODE AND IN THIS CASE ONLY ONE.
!     FOR SURE, K IS NOT EMPTY
!
            IF (IPO(IKLE(KELEM,1)).EQ.0) K=1
            IF (IPO(IKLE(KELEM,2)).EQ.0) K=2
            IF (IPO(IKLE(KELEM,3)).EQ.0) K=3
            KP = IKLE(KELEM,K)
!
            IF ((X(KP)-X(IP(I)))*(Y(IP(ISUI(J)))-Y(IP(I))).GT.
     &          (Y(KP)-Y(IP(I)))*(X(IP(ISUI(J)))-X(IP(I))).AND.
     &          (X(KP)-X(IP(J)))*(Y(IP(ISUI(J)))-Y(IP(J))).LT.
     &          (Y(KP)-Y(IP(J)))*(X(IP(ISUI(J)))-X(IP(J)))) THEN
!
              ISWAP = ISWAP + 1
              IKLE(IELEM,I) = KP
              IKLE(KELEM,ISUI(K)) = IP(ISUI(J))
!
              WRITE(LU,4080) X(IP(I)),Y(IP(I)),
     &                       X(IP(J)),Y(IP(J))
!
            ELSE
!
              KSWAP = KSWAP + 1
!
            ENDIF
          ENDIF
        ENDDO
      ENDDO
!
!=======================================================================
!
      WRITE(LU,4100) ITEST,NPOIN,NELEM,ISWAP
!
      IF (KSWAP.NE.0) THEN
        WRITE(LU,4200) KSWAP
      ENDIF
!
 4000 FORMAT(//,1X,'**************************************************',
     &        /,1X,'THE MAXIMUM NUMBER OF OVERSTRESSED TRIANGLES   ',
     &        /,1X,'IS',I5,' : IT IS GREATER IN YOUR CASE ||',
     &        /,1X,'**************************************************')
 4050 FORMAT(//,1X,'OVERSTRESSED ELEMENTS ARE CANCELLED',/,
     &          1X,'-----------------------------------',/)
 4070 FORMAT   (1X,'ADDITIONAL NODE AT CENTRE OF TRIANGLE :',/,
     &          1X,'(',D9.3,',',D9.3,'),(',D9.3,',',D9.3,'),',
     &             '(',D9.3,',',D9.3,')')
 4080 FORMAT   (1X,'SWAP OF FACE :',/,
     &          1X,'(',D9.3,',',D9.3,'),(',D9.3,',',D9.3,')')
 4100 FORMAT (/,1X,'NUMBER OF CANCELLED ELEMENTS : ',I5,/,
     &          1X,'AFTER BEING CANCELLED :',/,
     &          1X,'          NUMBER OF POINTS      : ',I5,/,
     &          1X,'          NUMBER OF ELEMENTS    : ',I5,//,
     &          1X,'MOREOVER,',I4,' TRIANGLES HAVE BEEN SWAPPED',//)
 4200 FORMAT   (1X,'      BUT',I4,' COULD NOT BE',//)
!
      RETURN
      END
