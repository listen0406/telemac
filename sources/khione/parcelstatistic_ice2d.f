!                 ********************************
                  SUBROUTINE PARCELSTATISTIC_ICE2D
!                 ********************************
!
     & (NELEM,NPOIN,KNP,NPARELM,NPARSINEL,NPARSONOD,NODE1,NODE2,NODE3,
     &  MESH)
!***********************************************************************
! TELEMAC2D   V8P0                                   19/12/2018
!***********************************************************************
!
!brief    NEIGHBORING ELEMENTS AND NODES FOR AN ICE PARTICLE
!
!history  FENGBIN.(UK) S. BOURBAN & R. ATA
!+        24/12/2018
!+        V8P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->|
!| WINDX,WINDY    |-->|
!| PLUIE          |-->|
!| MESH           |-->|
!| MAXFRO         |-->|
!| MARDAT,MARTIM  |-->|
!| NPOIN          |-->|
!| NELEM,NELMAX   |-->|
!| CHESTR         |-->|
!| U              |-->|
!| V              |-->|
!| H              |-->|
!| X,Y            |-->|
!| INDT          |-->| INDEX OF TEMPERATURE IN TRACER TABLE
!| T              |-->| TABLE OF ALL TRACERS (TEMPERATURE,FRAZIL,ETC.)
!| T1,T2,T3       |<->| WORKING ARRAYS
!| ZF             |-->| BATHYMTRY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_KHIONE, EX_PARCELSTAT => PARCELSTATISTIC_ICE2D
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NPOIN,KNP,NODE1(NELEM),NODE2(NELEM)
      INTEGER, INTENT(IN) :: NODE3(NELEM),NPARELM(KNP)
      INTEGER, INTENT(INOUT) :: NPARSINEL(NELEM),NPARSONOD(NPOIN)
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,NIE,K1,K2,K3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     PARCEL NUMBER IN EACH ELEMENT

      DO K = 1, NELEM
        NPARSINEL(K) = 0
      ENDDO
!
      DO K = 1, NPOIN
        NPARSONOD(K) = 0
      ENDDO
!
      DO K = 1, KNP
        NIE = NPARELM(K)
        IF (NIE.GE.1.AND.NIE.LE.NELEM) THEN
          NPARSINEL(NIE) = NPARSINEL(NIE) + 1
          K1 = NODE1(NIE)
          K2 = NODE2(NIE)
          K3 = NODE3(NIE)
          NPARSONOD(K1) = NPARSONOD(K1) + 1
          NPARSONOD(K2) = NPARSONOD(K2) + 1
          NPARSONOD(K3) = NPARSONOD(K3) + 1
        ENDIF
      ENDDO
!     
!     FOR PARALLEL
      IF(NCSIZE.GT.1) CALL PARCOM2I
     &    (NPARSONOD,NPARSONOD,NPARSONOD,
     &     NPOIN,1,2,1,MESH)
!
!      MAXPARINELE = 0
!      DO 40 I = 1, NEL
!         IF (NPARSINEL(I).GT.MAXPARINELE) THEN
!             MAXPARINELE = NPARSINEL(I)
!             NELENO = I
!          END IF
!  40 	CONTINUE
!      
      RETURN
      END SUBROUTINE PARCELSTATISTIC_ICE2D
