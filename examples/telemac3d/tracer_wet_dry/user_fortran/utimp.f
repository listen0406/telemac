!                    ****************
                     SUBROUTINE UTIMP
!                    ****************
!
     & (GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
!***********************************************************************
! TELEMAC3D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    PRINTS OUT SPECIFIC RESULTS
!+               (SEE THE LIST OF VARIABLES IN DECLARATIONS_TELEMAC3D).
!+
!+            FOR BIEF_OBJ STRUCTURES, THE DOUBLE PRECISION ARRAY
!+                IS IN COMPONENT R, E.G. U%R FOR THE VELOCITY.
!
!history  C LE NORMANT(LNH)    ; F LEPEINTRE (LNH)
!+        25/11/97
!+        V5P2
!+
!
!history  JACEK A. JANKOWSKI PINXIT
!+        **/03/99
!+
!+   FORTRAN95 VERSION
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
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GRADEBL        |-->| NUMBER OF FIRST TIME STEP FOR GRAPHIC PRINTOUTS
!| GRAPRDL        |-->| GRAPHIC PRINTOUT PERIOD
!| LISDEBL        |-->| NUMBER OF FIRST TIME STEP FOR LISTING PRINTOUTS
!| LISPRDL        |-->| LISTING PRINTOUT PERIOD
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: GRADEBL,GRAPRDL,LISDEBL,LISPRDL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION P_DSUM
      EXTERNAL         P_DSUM
      DOUBLE PRECISION EpTOT
      DOUBLE PRECISION EcTOT,ETOT
      TYPE(BIEF_OBJ) EpLOC, ETA
      TYPE(BIEF_OBJ) EcLOC,UM,UM1,U_2,V_2,W_2,UVW
      DOUBLE PRECISION PI
      PARAMETER (PI = 3.1415926535897932384626433D0)

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IVAR,J,NRFO,INUM(14),IH
!
      DOUBLE PRECISION XMES(14),YMES(14),HAUT(14),ARR_TIME(3)
!
      DOUBLE PRECISION P_DMAX,P_DMIN
      DOUBLE PRECISION PERDUE,RELATI,PERDUE_T,RELATI_T, MASS_T_0
      EXTERNAL P_DMAX,P_DMIN
      LOGICAL FIND_ARR_TIME(3)
      LOGICAL DEJA_UTIMP
!
      DATA    DEJA_UTIMP /.FALSE./
!
      INTRINSIC MOD
!
      SAVE MASS_T_0
      SAVE INUM,IH,HAUT,ARR_TIME,FIND_ARR_TIME,DEJA_UTIMP
!
      INTEGER I,IELEM,I1,I2,I3
      DOUBLE PRECISION X1_2D,Y1_2D,X2_2D,Y2_2D,X3_2D,Y3_2D
      DOUBLE PRECISION DETM
!***********************************************************************
! USER OUTPUT ACCORDING TO THE VALUES: TO BE IMPLEMENTED
!
      IF(LT.EQ.1) THEN
         NRFO = T3D_FILES(T3DRFO)%LU
         WRITE(NRFO,*) "VOLUMES"
         WRITE(NRFO,1003) 'TIME',INT(0),'  CREATED ',
     &        DT*FLUXTOTCUM,' S = ',MASINI_WATER,' M3'
      ENDIF
      IF(mod(LT,GRAPRD).EQ.0) THEN
         NRFO = T3D_FILES(T3DRFO)%LU
         IF(LT.NE.0) THEN
            WRITE(NRFO,1003) 'TIME',INT(AT),'  CREATED ',
     &           DT*FLUXTOTCUM,' S = ',MASSE_WATER,' M3'
         ENDIF
      ENDIF
      IF(LT.EQ.NIT) THEN
         NRFO = T3D_FILES(T3DRFO)%LU
         PERDUE = MASINI_WATER-MASSE_WATER-DT*FLUXTOTCUM
         WRITE(NRFO,*) "VOLUME LOST = ", PERDUE
         RELATI = PERDUE/(MASINI_WATER)
         WRITE(NRFO,*) "RELATIVE ERROR = ", RELATI
      ENDIF

      IF(NCSIZE.GT.1) THEN
         IF(IPID.EQ.0) THEN
            IF(LT.EQ.1) THEN
             OPEN(UNIT=1846986,FILE='../tracer.txt')
             WRITE(1846986,*) 'MASS'
             MASS_T_0 = MASSE%R(6) ! NOT MASINI%R(6)=0...
             WRITE(1846986,1003) 'TIME',INT(0),'  CREATED ',
     &           DT*FLUCUM%R(6),' S = ',MASS_T_0,' M3'
             CLOSE(1846986)
            ELSEIF(mod(LT,GRAPRD).EQ.0) THEN
             OPEN(UNIT=1846986,FILE='../tracer.txt',
     &            POSITION='append')
             WRITE(1846986,1003) 'TIME',INT(AT),'  CREATED ',
     &           DT*FLUCUM%R(6),' S = ',MASSE%R(6),' M3'
             CLOSE(1846986)
            ENDIF
            IF(LT.EQ.NIT) THEN
             OPEN(UNIT=1846986,FILE='../tracer.txt',
     &            POSITION='append')
             PERDUE_T = MASS_T_0-MASSE%R(6)-DT*FLUCUM%R(6)
             WRITE(1846986,*) "MASS LOST = ", PERDUE_T
             !RELATI_T = PERDUE_T/(MASS_T_0)
             !WRITE(1846986,*) "RELATIVE ERROR = ", RELATI_T
            ENDIF
         ENDIF
      ELSE
         IF(LT.EQ.1) THEN
            OPEN(UNIT=1846986,FILE='../tracer.txt')
            WRITE(1846986,*) "MASS"
            MASS_T_0 = MASSE%R(6) ! NOT MASINI%R(6)=0...
            WRITE(1846986,1003) 'TIME',INT(0),'  CREATED ',
     &           DT*FLUCUM%R(6),' S = ',MASS_T_0,' M3'
            CLOSE(1846986)
         ELSEIF(mod(LT,GRAPRD).EQ.0) THEN
            OPEN(UNIT=1846986,FILE='../tracer.txt',
     &           POSITION='append')
            WRITE(1846986,1003) 'TIME',INT(AT),'  CREATED ',
     &           DT*FLUCUM%R(6),' S = ',MASSE%R(6),' M3'
            CLOSE(1846986)
         ENDIF
         IF(LT.EQ.NIT) THEN
            OPEN(UNIT=1846986,FILE='../tracer.txt',
     &           POSITION='append')
            PERDUE_T = MASS_T_0-MASSE%R(6)-DT*FLUCUM%R(6)
            WRITE(1846986,*) "MASS LOST = ", PERDUE_T
            !RELATI_T = PERDUE_T/(MASS_T_0)
            !WRITE(1846986,*) "RELATIVE ERROR = ", RELATI_T
         ENDIF
      ENDIF

!-----------------------------------------------------------------------
! ENERGY CONSERVATION
!-----------------------------------------------------------------------
!     POTENTIAL ENERGY
! -------------------
!     HEIGHT SQUARE

      ALLOCATE(ETA%R(MESH2D%NPOIN))
      ALLOCATE(EpLOC%R(MESH2D%NPOIN))
      ALLOCATE(EcLOC%R(MESH2D%NPOIN))
      ALLOCATE(UM%R(MESH2D%NPOIN))
      ALLOCATE(UM1%R(MESH2D%NPOIN))
      ALLOCATE(U_2%R(MESH3D%NPOIN))
      ALLOCATE(V_2%R(MESH3D%NPOIN))
      ALLOCATE(W_2%R(MESH3D%NPOIN))
      ALLOCATE(UVW%R(MESH3D%NPOIN))
!     ALLOCATIONS ERREUR SURFACE LIBRE ET ENERGIES
!     ALLOCATION TABLEAU CALCUL ERREUR SURFACE LIBRE
      CALL BIEF_ALLVEC(1, ETA,'ETA     ',IELM2H, 1,1,MESH2D)
!     ALLOCATION TABLEAUX ENERGIES POTENTIELLE
      CALL BIEF_ALLVEC(1, EpLOC,'EpLOC   ',IELM2H, 1,1,MESH2D)
!
!     ALLOCATION TABLEAUX ENERGIES CINETIQUES
      CALL BIEF_ALLVEC(1, UM,'UM      ',IELM2H, 1,1,MESH2D)
      CALL BIEF_ALLVEC(1, UM1,'UM1     ',IELM2H, 1,1,MESH2D)
      CALL BIEF_ALLVEC(1, U_2,'U_2     ',IELM3,  1,2,MESH3D)
      CALL BIEF_ALLVEC(1, V_2,'V_2     ',IELM3,  1,2,MESH3D)
      CALL BIEF_ALLVEC(1, W_2,'W_2     ', IELM3,  1, 1,MESH3D)
      CALL BIEF_ALLVEC(1, UVW,'UVW     ',IELM3,  1,2,MESH3D)
      CALL BIEF_ALLVEC(1, EcLOC,'EcLOC   ',IELM2H, 1,1,MESH2D)

      ETA%TYPE = 2
      EpLOC%TYPE = 2
      EcLOC%TYPE = 2
      UM%TYPE = 2
      U_2%TYPE = 2
      V_2%TYPE = 2
      W_2%TYPE = 2
      UVW%TYPE = 2
      SVIDE%TYPE = 2

      CALL OS('X=YZ     ' , X=ETA , Y=H  , Z=H)
!
! CALCUL :  0.5*rho*g* int_S ETA PSII PSJ dS
      CALL VECTOR(EpLOC,'=     ','MASVEC          ',
     &     IELM2H,
     &     4.905D0,ETA,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &     MESH2D,MSK,MASKEL)
!
!     CALCUL DE ENERGIE POTENTIELLE TOTALE
      EpTOT = 0.D0
      IF(NCSIZE.GT.1) THEN
         DO I=1,NPOIN2
            EpTOT = EpTOT + EpLOC%R(I)
         ENDDO
      ELSE
         DO I=1,NPOIN2
            EpTOT = EpTOT + EpLOC%R(I)
         ENDDO
      ENDIF
!
!
! KINETIC ENERGY
! -----------------
!
! VELOCITY SQUARE
      CALL OS('X=YZ     ' , X=U_2 , Y=U  , Z=U  )
      CALL OS('X=YZ     ' , X=V_2 , Y=V  , Z=V  )
      CALL OS('X=YZ     ' , X=W_2 , Y=W  , Z=W  )
      CALL OS('X=Y+Z    ' , X=UVW , Y=U_2  , Z=V_2  )
      CALL OS('X=Y+Z    ' , X=UVW , Y=UVW  , Z=W_2  )
!
! MEAN VELOCITY ALONG THE VERTICAL (NOT DIVIDED BY H)
      CALL VERMOY(UM1%R,SVIDE%R,UVW%R,SVIDE%R,1,Z,
     &     T3_01%R,T3_02%R,T3_03%R,1,NPLAN,NPOIN2,NPLAN,OPTBAN)
      CALL OS('X=YZ    ' , X=UM , Y=UM1  , Z=H )
!
! FORMULA : 0.5*rho*int_S UM PSII PSJ dS      0.5*rho = 0.5D0
      CALL VECTOR(EcLOC,'=     ','MASVEC          ',
     &     IELM2H,
     &     0.5D0,UM,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &     MESH2D,MSK,MASKEL)
!
! TOTAL KINETIC ENERGY
      EcTOT = 0.D0
      IF(NCSIZE.GT.1) THEN
         DO I=1,NPOIN2
            EcTOT = EcTOT + EcLOC%R(I)
         ENDDO
      ELSE
         DO I=1,NPOIN2
            EcTOT = EcTOT + EcLOC%R(I)
         ENDDO
      ENDIF
!
!     TOTAL ENERGY
!     --------------
      IF(NCSIZE.GT.1) THEN
         EpTOT = P_DSUM(EpTOT)
         EcTOT = P_DSUM(EcTOT)
      ENDIF
      ETOT = EpTOT+EcTOT

      IF(NCSIZE.GT.1) THEN
         IF(IPID.EQ.0) THEN
            IF(LT.EQ.0) THEN
               OPEN(UNIT=1846987,FILE='../energie.txt')
            ELSE
               OPEN(UNIT=1846987,FILE='../energie.txt',
     &              POSITION='append')
            ENDIF
            WRITE(1846987,1004) AT , EcTOT, EpTOT, ETOT
            CLOSE(1846987)
         ENDIF
      ELSE
         IF(LT.EQ.0) THEN
            OPEN(UNIT=1846987,FILE='../energie.txt')
         ELSE
            OPEN(UNIT=1846987,FILE='../energie.txt',
     &           POSITION='append')
         ENDIF
         WRITE(1846987,1004) AT , EcTOT, EpTOT, ETOT
         CLOSE(1846987)
      ENDIF
!---------------------------------------------------------------------------

      IF(LT.EQ.NIT) THEN
!     MASS FILE
         OPEN(UNIT=561456,FILE="../mass.txt")
         !MASS MATRIX CALCULATION
         DO I=1,MESH2D%NPOIN
            MESH2D%M%D%R(I)=0.D0
         ENDDO
         DO IELEM=1,MESH2D%NELEM
            I1 = MESH2D%IKLE%I(              IELEM)
            I2 = MESH2D%IKLE%I(  MESH2D%NELMAX+IELEM)
            I3 = MESH2D%IKLE%I(2*MESH2D%NELMAX+IELEM)
!     GET THE COORDINATES OF EACH POINT OF THE COARSE ELEMENT
            X1_2D = MESH2D%X%R(I1)
            X2_2D = MESH2D%X%R(I2)
            X3_2D = MESH2D%X%R(I3)
            Y1_2D = MESH2D%Y%R(I1)
            Y2_2D = MESH2D%Y%R(I2)
            Y3_2D = MESH2D%Y%R(I3)
            DETM  = ((X2_2D-X1_2D)*(Y3_2D-Y1_2D)-
     &           (X3_2D-X1_2D)*(Y2_2D -Y1_2D))/3.D0
            MESH2D%M%D%R(I1)=MESH2D%M%D%R(I1)+DETM
            MESH2D%M%D%R(I2)=MESH2D%M%D%R(I2)+DETM
            MESH2D%M%D%R(I3)=MESH2D%M%D%R(I3)+DETM
         ENDDO
         DO I=1,MESH2D%NPOIN
            WRITE(561456,*) MESH2D%M%D%R(I)
         ENDDO
         CLOSE(561456)

      ENDIF
!
 1001 FORMAT((A,I3,A,F6.2,A))
 1002 FORMAT((A,F7.1,A))
 1003 FORMAT((A,I7,A,E25.17,A,E25.17,A))
 1004 FORMAT((E15.6,E25.10,E25.10,E25.10))
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE UTIMP
