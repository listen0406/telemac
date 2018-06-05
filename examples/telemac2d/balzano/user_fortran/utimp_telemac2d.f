!                    **************************
                     SUBROUTINE UTIMP_TELEMAC2D
!                    **************************
!
     &(LTL,ATL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    WRITES OUT ADDITIONAL OUTPUT REQUIRED BY THE USER.
!
!note     THIS SUBROUTINE IS CALLED IN THE SAME PLACES AS THE
!+                MAIN TELEMAC2D OUTPUT SUBROUTINE (NAMED DESIMP),
!+                I.E. CALLED TWICE:
!+
!note   (1) ONCE PER RUN, WHEN LTL==0, INDEPENDENTLY OF WHETHER
!+             'OUTPUT OF INITIAL CONDITIONS : YES' IS SET OR NOT
!note   (2) EACH TIME STEP JUST AFTER DESIMP-OUTPUT
!
!warning  USER SUBROUTINE; DOES NOTHING BY DEFAULT
!
!history  JACEK A. JANKOWSKI PINXIT, BAW KARLSRUHE, JACEK.JANKOWSKI@BAW.DE
!+        **/08/2003
!+        V5P4
!+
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
!| ATL            |-->| TIME OF TIME STEP, IN SECONDS
!| GRADEBL        |-->| FIRST TIME STEP FOR GRAPHIC OUTPUTS
!| GRAPRDL        |-->| PERIOD OF GRAPHIC OUTPUTS
!| LISDEBL        |-->| FIRST TIME STEP FOR LISTING OUTPUTS
!| LISPRDL        |-->| PERIOD OF LISTING OUTPUTS
!| LTL            |-->| CURRENT TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: ATL
      INTEGER, INTENT(IN) :: LTL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IVAR,J,NRFO,INUM(14),IH,I,ITRAC, NFO1
!
      DOUBLE PRECISION ERREUR,FLUX1,PERDUE,DENOM,RELATI

      DOUBLE PRECISION XMES(14),YMES(14),HAUT(14),ARR_TIME(3)
!
      DOUBLE PRECISION P_DMAX,P_DMIN,P_DSUM
      EXTERNAL P_DMAX,P_DMIN,P_DSUM
      LOGICAL FIND_ARR_TIME(3)
      LOGICAL DEJA_UTIMP
!
      DATA    DEJA_UTIMP /.FALSE./
!
      SAVE INUM,IH,HAUT,ARR_TIME,FIND_ARR_TIME,DEJA_UTIMP
      DOUBLE PRECISION ERRL1,ERRL2,ERRLINF,A
!
      INTEGER IREF
      DOUBLE PRECISION TIMEREF
      INTEGER FINDREF(500)

      INTEGER IELEM,I1,I2,I3
      DOUBLE PRECISION X1,Y1,X2,Y2,X3,Y3
      DOUBLE PRECISION DETM
!*********************************************************************** 
      TYPE(BIEF_OBJ) EcLOC, EpLOC, ETA
      TYPE(BIEF_OBJ) UM, U_2, V_2, UV
      TYPE(BIEF_OBJ) SVIDE
      DOUBLE PRECISION EpTOT
      DOUBLE PRECISION EcTOT,ETOT
!***********************************************************************
!***********************************************************************
!     USER OUTPUT
! ALLOCATION TABLEAUX ENERGIES POTENTIELLE
      ALLOCATE(ETA%R(NPOIN))
      ALLOCATE(EpLOC%R(NPOIN))
      ALLOCATE(EcLOC%R(NPOIN))
      ALLOCATE(UM%R(NPOIN))
      ALLOCATE(U_2%R(NPOIN))
      ALLOCATE(V_2%R(NPOIN))
      ALLOCATE(UV%R(NPOIN))
      ALLOCATE(SVIDE%R(NPOIN))
      CALL BIEF_ALLVEC(1, ETA,'ETA     ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, EpLOC,'EpLOC   ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, EcLOC,'EcLOC   ',IELMH, 1,1,MESH)
     
!     ALLOCATION TABLEAUX ENERGIES CINETIQUES
      CALL BIEF_ALLVEC(1, UM,'UM      ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, U_2,'U_2     ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, V_2,'V_2     ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, UV,'UV     ',IELMH, 1,1,MESH)
      CALL BIEF_ALLVEC(1, SVIDE,'SVIDE   ',IELMH, 1,1,MESH)
!     
      ETA%R(:) = 0.
      EpLOC%R(:) = 0.
      EcLOC%R(:) = 0.
      UM%R(:) = 0.
      U_2%R(:) = 0.
      V_2%R(:) = 0.
      UV%R(:) = 0.
      SVIDE%R(:) = 0.
      
      ETA%TYPE = 2
      EpLOC%TYPE = 2
      EcLOC%TYPE = 2
      UM%TYPE = 2
      U_2%TYPE = 2
      V_2%TYPE = 2
      UV%TYPE = 2
      SVIDE%TYPE = 2
      
!-----------------------------------------------------------------------
! CONSERVATION DE ENERGIE
!-----------------------------------------------------------------------

      IF(mod(LT,LEOPRD).EQ.0) THEN
!     CALCUL DE LA HAUTEUR AU CARRE
         CALL OS('X=YZ    ' , X=ETA , Y=H  , Z=H)
!
!     CALCUL :  0.5*g* int_S ETA PSII PSJ dS
         CALL VECTOR(EpLOC,'=     ','MASVEC          ',
     &        IELMH,
     &        4.905D0,ETA,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &        MESH,MSK,MASKEL)
         
! CALCUL DE ENERGIE POTENTIELLE TOTALE
         EpTOT = 0.D0

         DO I=1,NPOIN
            EpTOT = EpTOT + EpLOC%R(I)
         ENDDO
      
!----------------------------     
!ENERGIE CINETIQUE
!----------------------------
!        
! CALCUL : 0.5*int_S H*U^2 PSII PSJ dS
         CALL OS('X=YZ    ' , X=U_2 , Y=U  , Z=U )
         CALL OS('X=YZ    ' , X=V_2 , Y=V  , Z=V )
         CALL OS('X=Y+Z    ' , X=UV , Y=U_2  , Z=V_2  ) 
         CALL OS('X=YZ     ' , X=UM , Y=UV  , Z=H  )

         CALL VECTOR(EcLOC,'=     ','MASVEC          ',
     &        IELMH,
     &        0.5D0,UM,SVIDE,SVIDE,SVIDE,SVIDE,SVIDE,
     &        MESH,MSK,MASKEL)
!----------------------------
!ENERGIE CINETIQUE TOTALE
!!----------------------------       
         EcTOT = 0.D0

         DO I=1,NPOIN
            EcTOT = EcTOT + EcLOC%R(I)
         ENDDO
!----------------------------     
!ENERGIE TOTALE
!----------------------------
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
     &                 POSITION='append')
               ENDIF
               WRITE(1846987,1004) AT , EcTOT, EpTOT, ETOT
               CLOSE(1846987)
            ENDIF
         ELSE
            IF(LT.EQ.0) THEN
               OPEN(UNIT=1846987,FILE='../energie.txt')
            ELSE
               OPEN(UNIT=1846987,FILE='../energie.txt',
     &              POSITION='append')
            ENDIF
            WRITE(1846987,1004) AT , EcTOT, EpTOT, ETOT
            CLOSE(1846987)
         ENDIF
      ENDIF   
   
      DEALLOCATE(ETA%R)
      DEALLOCATE(EpLOC%R)
      DEALLOCATE(EcLOC%R)
      DEALLOCATE(UM%R)
      DEALLOCATE(U_2%R)
      DEALLOCATE(V_2%R)
      DEALLOCATE(UV%R)
      DEALLOCATE(SVIDE%R)
      
      CALL BIEF_DEALLVEC(ETA)
      CALL BIEF_DEALLVEC(EpLOC)
      CALL BIEF_DEALLVEC(EcLOC)
     
!     ALLOCATION TABLEAUX ENERGIES CINETIQUES
      CALL BIEF_DEALLVEC(UM)
      CALL BIEF_DEALLVEC(U_2)
      CALL BIEF_DEALLVEC(V_2)
      CALL BIEF_DEALLVEC(UV)
      CALL BIEF_DEALLVEC(SVIDE)

!--------------------------------------------------------------------------      
!
      IF(IPID.EQ.0) THEN
         IF(LT.EQ.1) THEN
            NRFO = T2D_FILES(T2DRFO)%LU
            WRITE(NRFO,*) "VOLUMES"
            WRITE(NRFO,1003) 'TIME ',INT(0),' S = ',MASSE0,' M3'
         ENDIF
         IF(mod(LT,LEOPRD).EQ.0) THEN
            NRFO = T2D_FILES(T2DRFO)%LU
            IF(LT.NE.0) THEN
               WRITE(NRFO,1003) 'TIME ',INT(AT),' S = ',MASSE2,' M3'
            ENDIF           
         ENDIF
         IF(LT.EQ.NIT) THEN
            NRFO = T2D_FILES(T2DRFO)%LU
            PERDUE = MASSE0+MASSET+MASENT-MASSE2
            WRITE(NRFO,*) "VOLUME LOST = ", PERDUE
            RELATI = PERDUE/(MASSE0+MASSET+MASENT)
            WRITE(NRFO,*) "RELATIVE ERROR = ", RELATI
         ENDIF
      ENDIF
         
!
      
!-----------------------------------------------------------------------
      !RUN JUST ONCE IN SEQUENTIAL AND SAVE
      IF(LT.EQ.0) THEN
!     MASS FILE
         OPEN(UNIT=561456,FILE="../mass.txt")                
         !MASS MATRIX CALCULATION  
         DO I=1,MESH%NPOIN
            MESH%M%D%R(I)=0.D0
         ENDDO
         DO IELEM=1,MESH%NELEM
            I1 = MESH%IKLE%I(              IELEM)
            I2 = MESH%IKLE%I(  MESH%NELMAX+IELEM)
            I3 = MESH%IKLE%I(2*MESH%NELMAX+IELEM)
!     GET THE COORDINATES OF EACH POINT OF THE COARSE ELEMENT
            X1 = MESH%X%R(I1)
            X2 = MESH%X%R(I2)
            X3 = MESH%X%R(I3)
            Y1 = MESH%Y%R(I1)
            Y2 = MESH%Y%R(I2)
            Y3 = MESH%Y%R(I3)
            DETM  = ((X2-X1)*(Y3-Y1)-(X3-X1)*(Y2 -Y1))/3.D0
            MESH%M%D%R(I1)=MESH%M%D%R(I1)+DETM
            MESH%M%D%R(I2)=MESH%M%D%R(I2)+DETM
            MESH%M%D%R(I3)=MESH%M%D%R(I3)+DETM
         ENDDO     
         DO I=1,MESH%NPOIN
            WRITE(561456,*) MESH%M%D%R(I)
         ENDDO
         CLOSE(561456)
      ENDIF
!!-----------------------------------------------------------------------
      
 1001 FORMAT((A,I3,A,F6.2,A))
 1002 FORMAT((A,F7.1,A))
 1003 FORMAT((A,I7,A,E25.17,A))
 1004 FORMAT((E15.6,E25.10,E25.10,E25.10))
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE UTIMP_TELEMAC2D

