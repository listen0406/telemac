      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !BRIEF RUN A TIMESTEP IN TELEMAC2D only writting results
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !
      !HISTORY Y AUDOUIN (EDF R&D, LNHE)
      !+       21/08/2013
      !+       V6P3
      !+       CREATION OF THE FILE
      !
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      !PARAM INST   [IN,OUT]    THE INSTANCE
      !PARAM IERR      [OUT]    0 IF SUBROUTINE SUCCESSFULL,
      !+                        ERROR ID OTHERWISE
      !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      SUBROUTINE t2d_write_res(IERR)
!
      use bief
      use interface_telemac2d, dummy => t2d_write_res
      use declarations_telemac2d
      use declarations_telemac, only: coupling
      use algae_transp
      use gracestop
      USE TEL4DEL, ONLY: TEL4DELWAQ

      implicit none
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,            INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      INTEGER :: OLD_LEOPRD
      IERR = 0
!
!=======================================================================
!                      WRITES OUT THE RESULTS
!=======================================================================
!
      IF(ADJO) THEN
!
        IF(T2D_FILES(T2DRBI)%NAME.NE.' '.AND.
     &     INCLU2(ESTIME,'DEBUG')) THEN
          CALL BIEF_DESIMP(T2D_FILES(T2DRBI)%FMT,VARSORA,
     &                     NPOIN,T2D_FILES(T2DRBI)%LU,
     &                     -AT,LT,LISPRD,1,
     &                     SORLEOA,SORIMPA,MAXVAR,TEXTE,PTINIG,PTINIL)
        ENDIF
!
      ELSE
!
        ! Keeping in memory the value of leoprd as it will be
        ! set to 1 by preres_telemac2d on the last time step
        OLD_LEOPRD = LEOPRD
!
        CALL PRERES_TELEMAC2D()
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_DESIMP',LEO, LT, AT
        CALL BIEF_DESIMP(T2D_FILES(T2DRES)%FMT,VARSOR,
     &          NPOIN,T2D_FILES(T2DRES)%LU,AT,LT,
     &          LISPRD,OLD_LEOPRD,
     &          SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL,
     &          IIMP=IMP,ILEO=LEO,COMPGRAPH=COMPLEO)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_DESIMP',LEO
        IF(INCLUS(COUPLING,'KHIONE')) THEN
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING OUTPUT_KHIONE'
          CALL OUTPUT_KHIONE(
     &      TITCAS,        ! TITLE
     &      NPOIN,         ! LOCAL NUMBER OF POINTS
     &      AT,LT,         ! TIME AND TIME NUMBER
     &      MESH,
     &      VARSOR,        ! POINTERS TO TELEMAC VARIABLES
     &      MARDAT,        ! START DATE
     &      MARTIM,        ! START TIME
     &      .FALSE.,       ! WHETHER TO WRITE THE FILE HEADER
     &      .FALSE.,       ! WHETHER TO WRITE THE FILE MESH
     &      .TRUE.,        ! WHETEHR TO WRITE THE VARIABLES AT AT
     &      T)
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM OUTPUT_KHIONE'
        ENDIF
!
!
        IF(INCLUS(COUPLING,'DELWAQ')) THEN
!
!         T3 : MODIFIED DEPTH TO TAKE INTO ACCOUNT MASS-LUMPING
!              IN THE CONTINUITY EQUATION
          IF(ABS(1.D0-AGGLOC).GT.1.D-8) THEN
            CALL VECTOR(T3,'=','MASVEC          ',IELMH,
     &                  1.D0-AGGLOC,H ,S,S,S,S,S,MESH,MSK,MASKEL)
            IF(NCSIZE.GT.1) CALL PARCOM(T3,2,MESH)
            CALL OS('X=XY    ',X=T3 ,Y=UNSV2D)
            CALL OS('X=X+CY  ',X=T3 ,Y=H ,C=AGGLOC)
          ELSE
            CALL OS('X=Y     ',X=T3 ,Y=H )
          ENDIF
!
!         NOTE: FLODEL IS DONE IN CORRECTION_DEPTH_2D
!
          IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING TEL4DELWAQ'
          CALL TEL4DELWAQ(MESH%NPOIN,MESH%NPOIN,MESH%NSEG,
     &                 MESH%IKLE%I,MESH%ELTSEG%I,MESH%GLOSEG%I,
     &                 MESH%GLOSEG%DIM1,
     &                 MESH%X%R,MESH%Y%R,MESH%NPTFR,LIHBOR%I,
     &                 MESH%NBOR%I,1,AT,DT,LT,NIT,T3%R,HPROP%R,T3%R,
     &                 UDEL%R,VDEL%R,T%ADR(MAX(IND_S,1))%P%R,
     &                 T%ADR(MAX(IND_T,1))%P%R,
     &                 VISC%R,TITCAS,T2D_FILES(T2DGEO)%NAME,
     &                 T2D_FILES(T2DCLI)%NAME,WAQPRD,
     &                 T2DDL1,T2DDL2,T2DDL3,T2DDL5,T2DDL6,T2DDL7,
     &                 T2DL11,T2DDL4,T2DDL8,T2DDL9,T2DL10,
     &                 ENTET,NELEM,SALI_DEL,
     &                 TEMP_DEL,VELO_DEL,DIFF_DEL,
     &                 MARDAT,MARTIM,FLODEL%R,
     &                 V2DPAR%R,MESH%KNOLG%I,T2D_FILES)
          IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM TEL4DELWAQ'
!
        ENDIF
!
      ENDIF  !(ADJO)
!
!     OPTIONAL USER OUTPUT (COURTESY JACEK JANKOWSKI, BAW)
      IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING UTIMP_TELEMAC2D'
      CALL UTIMP_TELEMAC2D(LT,AT,PTINIG,LEOPRD,PTINIL,LISPRD)
      IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM UTIMP_TELEMAC2D'
!
!=======================================================================
!              COMPARISON AGAINST A REFERENCE FILE
!=======================================================================
!
!     THE VALIDA SUBROUTINE FROM THE BIEF LIBRARY IS STANDARD.
!     IT CAN BE MODIFIED BY THE USER FOR THEIR PARTICULAR CASE.
!     BUT THE CALL TO THE SUBROUTINE MUST STAY IN THE TIME LOOP.
!
      IF(VALID) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALLING BIEF_VALIDA'
        CALL BIEF_VALIDA(TB,TEXTPR,
     &                   T2D_FILES(T2DREF)%LU,T2D_FILES(T2DREF)%FMT,
     &                   VARSOR,TEXTE,
     &                   T2D_FILES(T2DRES)%LU,T2D_FILES(T2DRES)%FMT,
     &                   MAXVAR,NPOIN,LT,NIT,ALIRE)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM BIEF_VALIDA'
      ENDIF


!=======================================================================
!              REDEFINING THE ALGAE VARIABLES FOR THE NEXT
!                            TIME STEP
!=======================================================================
!
! UPDATE THE ALGAE VARIABLES AT T_0 FOR THE CALCULATIONS OF THE NEXT TIME STEP
      IF(ALGAE) THEN
        CALL OS('X=Y     ',X=U_X_AV_0,Y=U_X_AV)
        CALL OS('X=Y     ',X=U_Y_AV_0,Y=U_Y_AV)
        CALL OS('X=Y     ',X=U_Z_AV_0,Y=U_Z_AV)
        CALL OS('X=Y     ',X=K_AV_0,Y=K_AV)
        CALL OS('X=Y     ',X=EPS_AV_0,Y=EPS_AV)
        CALL OS('X=Y     ',X=U_X_0,Y=U_X)
        CALL OS('X=Y     ',X=U_Y_0,Y=U_Y)
        CALL OS('X=Y     ',X=U_Z_0,Y=U_Z)
        CALL OS('X=Y     ',X=V_X_0,Y=V_X)
        CALL OS('X=Y     ',X=V_Y_0,Y=V_Y)
        CALL OS('X=Y     ',X=V_Z_0,Y=V_Z)
      ENDIF
!
!=======================================================================
!
!  NEAT (PROGRAMMED) STOP OF THE MODEL:
!
      ! TODO: Move that in homere ?
      IF(ARRET1) THEN
        WRITE(LU,*)
        WRITE(LU,*) 'LIMIT VALUES TRESPASSED, TELEMAC-2D IS STOPPED'
        WRITE(LU,*)
        RETURN
      ENDIF
      IF(ARRET2) THEN
        WRITE(LU,*)
        WRITE(LU,*) 'STEADY STATE REACHED, TELEMAC-2D IS STOPPED'
        WRITE(LU,*)
        RETURN
      ENDIF
      IF(ARRET3) THEN
        CALL ENTETE(1,AT,LT)
        WRITE(LU,*)
        WRITE(LU,*) 'TELEMAC-2D CHECKPOINTED BY THE USER'
        WRITE(LU,*) 'USING SIGNAL ',SIGUSR1
        WRITE(LU,*)
        RETURN
      ENDIF
!
!     NOW ADVECTION SCHEME WILL BE CHANGED AND FLULIM
!     WILL NOT CORRESPOND TO IT.
!
      YAFLULIM=.FALSE.
      YAFLULIMEBE=.FALSE.
!
!-----------------------------------------------------------------------
!
!
      END SUBROUTINE t2d_write_res
