      PROGRAM TEST
        USE API_T2D
        USE BIEF, ONLY : INPOLY
        IMPLICIT NONE
        INTEGER ::  I, IERR, ID
        INTEGER :: NPOIN,NPTFR,NELEM,NTIME_STEPS
        CHARACTER(LEN=144) :: CAS_FILE, DICO_FILE, RES_FILE
        CHARACTER(LEN=40) :: VARNAME
        INTEGER LU,LNG
        INTEGER NELMAX
        INTEGER NSOM
!       PARAMETER FOR TELEMAC2D/MASCARET COUPLING
        ! TYPE FOR MASCARET BOUNDARY CONDITION
        TYPE BOUNDARY_T2D_MASCARET
          INTEGER I_DEBFIN1(2)
          INTEGER I_DEBFIN2(2)
          INTEGER I_DEBFIN3(2)
          LOGICAL BOUNDARY3_EXIST
        END TYPE
       
        TYPE(BOUNDARY_T2D_MASCARET) :: BOUNDARY
        INTEGER TYPE_CL_AVAL
        INTEGER TYPE_CL_AMONT
        INTEGER FLAG
        DOUBLE PRECISION SEUIL_H
        DOUBLE PRECISION HIMPO_AMONT
        DOUBLE PRECISION VIMPO_AMONT
        DOUBLE PRECISION HIMPO_AVAL
        DOUBLE PRECISION PAS_T
        DOUBLE PRECISION HPROJ_MASCARET
        DOUBLE PRECISION VPROJ_MASCARET
        DOUBLE PRECISION QPROJ_MASCARET
        DOUBLE PRECISION FR2D
        ! OUTPUT FOR WRITING
        LU=6
        ! 1 FOR FRENCH 2 FOR ENGLISH
        LNG=2
        ID = 0
        CAS_FILE = 't2d_porosite.cas'
        DICO_FILE = '/home/B61570/opentelemac/'
     &     //'branches/weirdfish/sources/telemac2d/'
     &     //'telemac2d.dico'
        RES_FILE='toto.srf'

        PRINT *, 'ID',ID
        CALL RUN_SET_CONFIG_T2D(ID,LU,LNG,IERR)
        PRINT *, 'ID',ID
        CALL CHECK_API('RUN_SET_CONFIG_T2D',IERR)

        PRINT *, 'ID',ID
        CALL RUN_READ_CASE_T2D(ID,CAS_FILE,DICO_FILE,IERR)
        CALL CHECK_API('RUN_READ_CASE_T2D',IERR)
        VARNAME = 'MODEL.RESULTFILE'
        CALL SET_STRING_T2D(ID,VARNAME,RES_FILE,144,IERR)
        CALL CHECK_API('SET_RESULTFILE',IERR)
        
        CALL RUN_ALLOCATION_T2D(ID,IERR)
        CALL CHECK_API('RUN_ALLOCATION_T2D',IERR)
 
        CALL RUN_INIT_T2D(ID,IERR)
        CALL CHECK_API('RUN_INIT_T2D',IERR)

        VARNAME = 'MODEL.NPOIN'
        CALL GET_INTEGER_T2D(ID, VARNAME, NPOIN, 0, 0, 0, IERR)
        CALL CHECK_API('GET_NPOIN',IERR)
        VARNAME = 'MODEL.NPTFR'
        CALL GET_INTEGER_T2D(ID, VARNAME, NPTFR, 0, 0, 0, IERR)
        CALL CHECK_API('GET_NPTFR',IERR)
        VARNAME = 'MODEL.NELEM'
        CALL GET_INTEGER_T2D(ID, VARNAME, NELEM, 0, 0, 0, IERR)
        CALL CHECK_API('GET_NELEM',IERR)
        VARNAME = 'MODEL.NELMAX'
        CALL GET_INTEGER_T2D(ID, VARNAME, NELMAX, 0, 0, 0, IERR)
        CALL CHECK_API('GET_NELMAX',IERR)
        VARNAME = 'MODEL.NTIMESTEPS'
        CALL GET_INTEGER_T2D(ID, VARNAME, NTIME_STEPS, 
     &                       0, 0, 0, IERR)
        CALL CHECK_API('GET_NTIMESTEP',IERR)
        PRINT *, NPOIN, NPTFR, NELEM, NTIME_STEPS
!
        NSOM = 4
!        XSOM(1) = -50.D0
!        XSOM(2) =  50.D0
!        XSOM(3) =  50.D0
!        XSOM(4) = -50.D0
!        YSOM(1) =-21.D0
!        YSOM(2) =-21.D0
!        YSOM(3) = 21.D0
!        YSOM(4) = 21.D0
!        VARNAME = 'MODEL.HBOR'
!        CALL GET_VAR_SIZE_T2D(ID,VARNAME,
!     &                    ARRAY_SIZE,I,I,IERR)
!        CALL CHECK_API('GET_VAR_SIZE',IERR)
!        WRITE(LU,*) 'HBOR :',ARRAY_SIZE,NPTFR
!        VARNAME = 'MODEL.POROSITY'
!        CALL GET_VAR_SIZE_T2D(ID,VARNAME,
!     &                    ARRAY_SIZE,I,I,IERR)
!        CALL CHECK_API('GET_VAR_SIZE',IERR)
!        WRITE(LU,*) 'POROSITE :',ARRAY_SIZE,NELEM
!        DO I=1,NELEM
!          VARNAME = 'MODEL.IKLE'
!          CALL GET_INTEGER_T2D(ID,VARNAME,IKLE1,I,0,0,IERR)
!          CALL CHECK_API('GET_IKLE',IERR)
!          CALL GET_INTEGER_T2D(ID,VARNAME,IKLE2,I+NELMAX,0,0,IERR)
!          CALL CHECK_API('GET_IKLE',IERR)
!          CALL GET_INTEGER_T2D(ID,VARNAME,IKLE3,I+2*NELMAX,0,0,IERR)
!          CALL CHECK_API('GET_IKLE',IERR)
!          VARNAME = 'MODEL.X'
!          CALL GET_DOUBLE_T2D(ID,VARNAME,X1,IKLE1,0,0,IERR)
!          CALL CHECK_API('GET_X',IERR)
!          CALL GET_DOUBLE_T2D(ID,VARNAME,X2,IKLE2,0,0,IERR)
!          CALL CHECK_API('GET_X',IERR)
!          CALL GET_DOUBLE_T2D(ID,VARNAME,X3,IKLE3,0,0,IERR)
!          CALL CHECK_API('GET_X',IERR)
!          VARNAME = 'MODEL.Y'
!          CALL GET_DOUBLE_T2D(ID,VARNAME,Y1,IKLE1,0,0,IERR)
!          CALL CHECK_API('GET_Y',IERR)
!          CALL GET_DOUBLE_T2D(ID,VARNAME,Y2,IKLE2,0,0,IERR)
!          CALL CHECK_API('GET_Y',IERR)
!          CALL GET_DOUBLE_T2D(ID,VARNAME,Y3,IKLE3,0,0,IERR)
!          CALL CHECK_API('GET_Y',IERR)
!!
!          XX1 = (X1+X2+X3)/3.D0
!          YY1 = (Y1+Y2+Y3)/3.D0
!!
!          VARNAME = 'MODEL.POROSITY'
!          IF(INPOLY(XX1,YY1,XSOM,YSOM,NSOM)) THEN
!            VALUE = 0.5D0 * (1.D0 + ABS(XX1/50.D0))
!            CALL SET_DOUBLE_T2D(ID,VARNAME,VALUE,I,0,0,IERR)
!            CALL CHECK_API('SET_POROS',IERR)
!          ELSE
!            VALUE = 1.D0
!            CALL SET_DOUBLE_T2D(ID,VARNAME,VALUE,I,0,0,IERR)
!            CALL CHECK_API('SET_POROS',IERR)
!          ENDIF
!!
!        ENDDO ! NELEM

        DO I=1,NTIME_STEPS
          CALL RUN_TIMESTEP_T2D(ID,IERR)
          CALL CHECK_API('RUN_TIMESTEP_T2D',IERR)
        ENDDO
        CALL RUN_FINALIZE_T2D(ID,IERR)
        CALL CHECK_API('RUN_FINALIZE',IERR)
      CONTAINS
        SUBROUTINE CHECK_API(FUNCT,IERR)
        CHARACTER(*),INTENT(IN) :: FUNCT
        INTEGER,INTENT(IN) :: IERR
!       PRINT *,'PASSED :',FUNCT
        IF(IERR.NE.0) THEN 
          CALL HANDLE_ERROR(IERR,ERR_MESS)
          WRITE(*,*) 'ERROR IN ',FUNCT,':',IERR
          WRITE(*,*) ERR_MESS
          STOP
        ENDIF
        END SUBROUTINE CHECK_API
!
!!!!!!! STUFF FOR MASCARET
!
        SUBROUTINE T2D_SET_BOUNDARY_T2D_MASCARET(DEBFIN1_1, DEBFIN1_2,
     &                       DEBFIN2_1, DEBFIN2_2, DEBFIN3_1, DEBFIN3_2)
          INTEGER, INTENT(IN) :: DEBFIN1_1, DEBFIN1_2,
     &                       DEBFIN2_1, DEBFIN2_2, DEBFIN3_1, DEBFIN3_2
!   
          BOUNDARY%I_DEBFIN1(1)=DEBFIN1_1
          BOUNDARY%I_DEBFIN1(2)=DEBFIN1_2
          BOUNDARY%I_DEBFIN2(1)=DEBFIN2_1
          BOUNDARY%I_DEBFIN2(2)=DEBFIN2_2
          BOUNDARY%I_DEBFIN3(1)=DEBFIN3_1
          BOUNDARY%I_DEBFIN3(2)=DEBFIN3_2
!         
          BOUNDARY%BOUNDARY3_EXIST=.TRUE.
          ! BIZARRE DANS LE SOURCE TELEMAC2D DE FZ ON TESTE AINSI ET PAS SUR I_DEBFIN3 : BUG ?
          IF (BOUNDARY%I_DEBFIN2(1) .EQ.  BOUNDARY%I_DEBFIN2(2)) THEN
            BOUNDARY%BOUNDARY3_EXIST=.FALSE.
          END IF
        END SUBROUTINE  T2D_SET_BOUNDARY_T2D_MASCARET
!!   
        SUBROUTINE T2D_CHANGE_BC_FROM_MASCARET(ID,IERR)
          INTEGER, INTENT(IN) :: ID
          INTEGER, INTENT(OUT) :: IERR
!
          INTEGER K,KNEXT
          INTEGER :: NUMLIQ_K, NBOR_K
          DOUBLE PRECISION :: WATER_DEPTH, BOTTOM_ELEVATION
          DOUBLE PRECISION :: NEBOR_K, HBOR_K, UBOR_K, VBOR_K
          CHARACTER(LEN=T2D_VAR_LEN) :: VARNAME
!
          SELECT CASE(TYPE_CL_AMONT)
          CASE (1)
            K=BOUNDARY%I_DEBFIN1(1)
            DO 
              ! KNEXT = KP1BOR(K)
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              ! LIHBOR(K) = 4
              VARNAME = 'MODEL.LIHBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,4,K,0,0,IERR)
              ! LIUBOR(K) = 6
              VARNAME = 'MODEL.LIUBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              ! LIVBOR(K) = 6
              VARNAME = 'MODEL.LIVBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              ! NUMLIQ_K = NUMLIQ(K)
              VARNAME = 'MODEL.NUMLIQ'
              CALL GET_INTEGER_T2D(ID,VARNAME, 
     &                  NUMLIQ_K,K,0,0,IERR)
              IF (NUMLIQ_K .GT. 0) THEN
                ! NBOR_K = NBOR(K)
                VARNAME = 'MODEL.NBOR'
                CALL GET_INTEGER_T2D(ID,VARNAME, 
     &                    NBOR_K,K,0,0,IERR)
                ! WATERDEPTH = H(NBOR(K))
                VARNAME = 'MODEL.WATERDEPTH'
                CALL GET_DOUBLE_T2D(ID,VARNAME,WATER_DEPTH,
     &                          NBOR_K,0,0,IERR)
                IF (WATER_DEPTH .GT. SEUIL_H) THEN
                  ! NEBOR_K = XNEBOR(K)
                  VARNAME = 'MODEL.XNEBOR'
                  CALL GET_DOUBLE_T2D(ID,VARNAME,NEBOR_K,
     &                          K,0,0,IERR)
                  UBOR_K = -NEBOR_K*VIMPO_AMONT
!
                  ! NEBOR_K = YNEBOR(K)
                  VARNAME = 'MODEL.YNEBOR'
                  CALL GET_DOUBLE_T2D(ID,VARNAME,NEBOR_K,
     &                          K,0,0,IERR)
                  VBOR_K = -NEBOR_K*VIMPO_AMONT
                ELSE
                  UBOR_K = 0.0D0
                  VBOR_K = 0.0D0
                END IF
                ! UBOR(K) = UBOR_K
                VARNAME = 'MODEL.UBOR'
                CALL SET_DOUBLE_T2D(ID,VARNAME,UBOR_K,
     &                        K,0,0,IERR)
                ! VBOR(K) = VBOR_K
                VARNAME = 'MODEL.VBOR'
                CALL SET_DOUBLE_T2D(ID,VARNAME,VBOR_K,
     &                        K,0,0,IERR)
              END IF
              IF (KNEXT == BOUNDARY%I_DEBFIN1(2)) EXIT
              K=KNEXT
            END DO  
          CASE (2)
            K=BOUNDARY%I_DEBFIN1(1)
            DO 
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              VARNAME = 'MODEL.LIHBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,5,K,0,0,IERR)
              VARNAME = 'MODEL.LIUBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              VARNAME = 'MODEL.LIVBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              VARNAME = 'MODEL.NBOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
              VARNAME = 'MODEL.BOTTOMELEVATION'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            BOTTOM_ELEVATION,NBOR_K,0,0,IERR)
!
              HBOR_K = MAX(0.D0,HIMPO_AMONT-BOTTOM_ELEVATION)
!
              VARNAME = 'MODEL.HBOR'
              CALL SET_DOUBLE_T2D(ID,VARNAME,HBOR_K,K,0,0,IERR)
              VARNAME = 'MODEL.NUMLIQ'
              CALL GET_INTEGER_T2D(ID,VARNAME, 
     &                  NUMLIQ_K,K,0,0,IERR)
              IF (NUMLIQ_K .GT. 0) THEN
                IF (HIMPO_AMONT-BOTTOM_ELEVATION .GT. 0.D0) THEN
                  VARNAME = 'MODEL.XNEBOR'
                  CALL GET_DOUBLE_T2D(ID,VARNAME,NEBOR_K,
     &                          K,0,0,IERR)
                  UBOR_K = -NEBOR_K*VIMPO_AMONT
!                 
                  VARNAME = 'MODEL.YNEBOR'
                  CALL GET_DOUBLE_T2D(ID,VARNAME,NEBOR_K,
     &                          K,0,0,IERR)
                  VBOR_K = -NEBOR_K*VIMPO_AMONT
                ELSE
                  UBOR_K = 0.0D0
                  VBOR_K = 0.0D0
                END IF
                VARNAME = 'MODEL.UBOR'
                CALL SET_DOUBLE_T2D(ID,VARNAME,UBOR_K,
     &                        K,0,0,IERR)
                VARNAME = 'MODEL.VBOR'
                CALL SET_DOUBLE_T2D(ID,VARNAME,VBOR_K,
     &                        K,0,0,IERR)
              END IF
              IF (KNEXT == BOUNDARY%I_DEBFIN1(2))  EXIT
              K=KNEXT
            END DO  
          CASE DEFAULT
             WRITE(LU,*) 'ERROR IN T2D_CHANGE_BC_FROM_MASCARET:' 
     &            //'TYPE_CL_AMONT MUST BE EQUAL TO 1 OR 2'
          END SELECT
          SELECT CASE(TYPE_CL_AVAL)
          CASE (1)
            K=BOUNDARY%I_DEBFIN3(1)
            DO 
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              VARNAME = 'MODEL.LIHBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,4,K,0,0,IERR)
              VARNAME = 'MODEL.LIUBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              VARNAME = 'MODEL.LIVBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,6,K,0,0,IERR)
              WRITE(LU,*) 'WARNING: VITESSE SORTANTE A L AVAL'
     &             //'DU 2D NON PROGRAMME'
              IF (KNEXT == BOUNDARY%I_DEBFIN3(2)) EXIT
              K=KNEXT
            END DO
          CASE (2)
            K=BOUNDARY%I_DEBFIN3(1)
            DO 
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              VARNAME = 'MODEL.LIHBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,5,K,0,0,IERR)
              VARNAME = 'MODEL.LIUBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,4,K,0,0,IERR)
              VARNAME = 'MODEL.LIVBOR'
              CALL SET_INTEGER_T2D(ID,VARNAME,4,K,0,0,IERR)
!
              VARNAME = 'MODEL.NBOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
              VARNAME = 'MODEL.BOTTOMELEVATION'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            BOTTOM_ELEVATION,NBOR_K,0,0,IERR)
!
              HBOR_K = MAX(0.D0,HIMPO_AMONT-BOTTOM_ELEVATION)
!
              VARNAME = 'MODEL.HBOR'
              CALL SET_DOUBLE_T2D(ID,VARNAME,HBOR_K,K,0,0,IERR)
              WRITE(LU,*) 'SET Z FOR POINT ', K, ', HIMPO:',
     &              HIMPO_AVAL, ', ZF:', BOTTOM_ELEVATION,
     &             ', HBOR%R_INPUT:', HBOR_K
              VARNAME = 'MODEL.WATERDEPTH'
              CALL SET_DOUBLE_T2D(ID,VARNAME,
     &                            HBOR_K,NBOR_K,0,0,IERR)
              IF (KNEXT == BOUNDARY%I_DEBFIN3(2)) EXIT
              K=KNEXT
            END DO
          CASE DEFAULT
            WRITE(LU,*) 'ERROR IN T2D_CHANGE_BC_FROM_MASCARET:' 
     &           //'TYPE_CL_AVAL MUST BE EQUAL TO 1 OR 2'
          END SELECT
        END SUBROUTINE T2D_CHANGE_BC_FROM_MASCARET
!    
        SUBROUTINE AP_T2D_COMPUTE_DATA_FOR_MASCARET_AMONT(ID,AT,IERR)
          DOUBLE PRECISION, INTENT(IN) :: AT
          INTEGER, INTENT(IN) :: ID
          INTEGER, INTENT(OUT) :: IERR
          INTEGER :: CPT2D
          INTEGER :: K,KNEXT
          DOUBLE PRECISION :: Z2DMIN
          DOUBLE PRECISION :: H2D1
          INTEGER :: NBOR_K
          DOUBLE PRECISION :: H_I, ZF_I, U_I, V_I
          CHARACTER(LEN=T2D_VAR_LEN) :: VARNAME
!
          PAS_T=AT
          HPROJ_MASCARET=0.D0
          IF (FLAG .NE. 1) THEN
            CPT2D=0
            Z2DMIN=1000.D0
            K=BOUNDARY%I_DEBFIN1(1)
            DO 
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              VARNAME = 'MODEL.NBOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
              VARNAME = 'MODEL.WATERDEPTH'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            H_I,NBOR_K,0,0,IERR)
              VARNAME = 'MODEL.BOTTOM_ELEVATION'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            ZF_I,NBOR_K,0,0,IERR)
              H2D1=H_I+ZF_I
              IF (H2D1 .LT. Z2DMIN) THEN
                Z2DMIN=H2D1
                CPT2D=K
              END IF
              IF (KNEXT == BOUNDARY%I_DEBFIN1(2)) EXIT
              K=KNEXT
            END DO
            HPROJ_MASCARET=Z2DMIN
            ! MESH%NBOR%I(CPT2D)
            VARNAME = 'MODEL.NBOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,CPT2D,0,0,IERR)
            ! U%R(MESH%NBOR%I(CPT2D))
            VARNAME = 'MODEL.VELOCITYU'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          U_I,NBOR_K,0,0,IERR)
            ! V%R(MESH%NBOR%I(CPT2D))
            VARNAME = 'MODEL.VELOCITYV'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          V_I,NBOR_K,0,0,IERR)
            ! H%R(MESH%NBOR%I(CPT2D))
            VARNAME = 'MODEL.WATER_DEPTH'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          H_I,NBOR_K,0,0,IERR)

            VPROJ_MASCARET=SQRT(U_I**2+V_I**2)
          
            FR2D=SQRT((U_I**2+V_I**2) /(H_I*9.81D0))
            VARNAME = 'MODLE.FLUX_BOUNDARIES'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          QPROJ_MASCARET,1,0,0,IERR)
          END IF
        END  SUBROUTINE AP_T2D_COMPUTE_DATA_FOR_MASCARET_AMONT 
!    
        SUBROUTINE T2D_COMPUTE_DATA_FOR_MASCARET_AVAL(ID,IERR)
          INTEGER, INTENT(IN) :: ID
          INTEGER, INTENT(OUT) :: IERR
          INTEGER :: CPT2D
          INTEGER :: K,KNEXT
          DOUBLE PRECISION :: Z2DMIN
          DOUBLE PRECISION :: H2D1
          DOUBLE PRECISION :: V2D1
          DOUBLE PRECISION :: X2D1
          DOUBLE PRECISION :: X2D2
          DOUBLE PRECISION :: Y2D1
          DOUBLE PRECISION :: Y2D2
          INTEGER :: NBOR_K, NBOR_KNEXT
          DOUBLE PRECISION :: H_I, H_I2, ZF_I, U_I, V_I, U_I2, V_I2
          CHARACTER(LEN=T2D_VAR_LEN) :: VARNAME
!
          HPROJ_MASCARET=0.D0
          IF (FLAG .NE. 1) THEN
            CPT2D=0
            Z2DMIN=1000.D0
            K=BOUNDARY%I_DEBFIN3(1)
            DO 
              ! MESH%KP1BOR%I(K)
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              ! MESH%NBOR%I(K)
              VARNAME = 'MODEL.NBOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
              ! H%R(MESH%NBOR%I(K))
              VARNAME = 'MODEL.WATERDEPTH'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            H_I,NBOR_K,0,0,IERR)
              ! ZF%R(MESH%NBOR%I(K))
              VARNAME = 'MODEL.BOTTOM_ELEVATION'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            ZF_I,NBOR_K,0,0,IERR)
              H2D1=H_I+ZF_I
              WRITE(LU,*) 'EXTRACT Z FOR POINT ', K, ', H:',
     &             H_I, ', ZF:', ZF_I,
     &              ', Z:', H2D1
              IF (H2D1 .LT. Z2DMIN) THEN
                 Z2DMIN=H2D1
                 CPT2D=K
              END IF
              IF (KNEXT == BOUNDARY%I_DEBFIN3(2)) EXIT
              K=KNEXT
            END DO
          END IF
          HPROJ_MASCARET=Z2DMIN
          ! MESH%NBOR%I(CPT2D)
          VARNAME = 'MODEL.NBOR'
          CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,CPT2D,0,0,IERR)
          ! U%R(MESH%NBOR%I(CPT2D))
          VARNAME = 'MODEL.VELOCITYU'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        U_I,NBOR_K,0,0,IERR)
          ! V%R(MESH%NBOR%I(CPT2D))
          VARNAME = 'MODEL.VELOCITYV'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        V_I,NBOR_K,0,0,IERR)
          ! H%R(MESH%NBOR%I(CPT2D))
          VARNAME = 'MODEL.WATER_DEPTH'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        H_I,NBOR_K,0,0,IERR)

          VPROJ_MASCARET=SQRT(U_I**2+V_I**2)
          QPROJ_MASCARET=0.D0
          K=BOUNDARY%I_DEBFIN3(1)
          DO 
            ! KNEXT = MESH%KP1BOR%I(K)
            VARNAME = 'MODEL.KP1BOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
            ! NBOR_I = MESH%NBOR%I(K)
            VARNAME = 'MODEL.NBOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
            ! MESH%NBOR%I(KNEXT)
            VARNAME = 'MODEL.NBOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_KNEXT,
     &                           KNEXT,0,0,IERR)
            ! H%R(MESH%NBOR%I(K))
            VARNAME = 'MODEL.WATERDEPTH'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          H_I,NBOR_K,0,0,IERR)
            ! H%R(MESH%NBOR%I(KNEXT))
            VARNAME = 'MODEL.WATERDEPTH'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          H_I2,NBOR_KNEXT,0,0,IERR)
            H2D1=0.5D0*(H_I+H_I2)
            IF (H2D1 .GT. 0.D0) THEN
              ! U_I = U%R(MESH%NBOR%I(K)
              VARNAME = 'MODEL.VELOCITYU'
              CALL GET_DOUBLE_T2D(ID,VARNAME,U_I,
     &                            NBOR_K,0,0,IERR)
              ! U_I2 = U%R(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.VELOCITYU'
              CALL GET_DOUBLE_T2D(ID,VARNAME,U_I2,
     &                            NBOR_KNEXT,0,0,IERR)
              ! V_I = V%R(MESH%NBOR%I(K)
              VARNAME = 'MODEL.VELOCITYV'
              CALL GET_DOUBLE_T2D(ID,VARNAME,V_I,
     &                            NBOR_K,0,0,IERR)
              ! V_I2 = V%R(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.VELOCITYV'
              CALL GET_DOUBLE_T2D(ID,VARNAME,V_I2,
     &                            NBOR_KNEXT,0,0,IERR)
              V2D1=0.5D0*(SQRT(U_I**2+V_I**2)
     &                    +SQRT(U_I2**2+V_I2**2))
              ! X2D1 = X(MESH%NBOR%I(K)
              VARNAME = 'MODEL.X'
              CALL GET_DOUBLE_T2D(ID,VARNAME,X2D1,
     &                            NBOR_K,0,0,IERR)
              ! X2D2 = X(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.X'
              CALL GET_DOUBLE_T2D(ID,VARNAME,X2D2,
     &                            NBOR_KNEXT,0,0,IERR)
              ! Y2D1 = X(MESH%NBOR%I(K)
              VARNAME = 'MODEL.Y'
              CALL GET_DOUBLE_T2D(ID,VARNAME,Y2D1,
     &                            NBOR_K,0,0,IERR)
              ! Y2D2 = X(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.Y'
              CALL GET_DOUBLE_T2D(ID,VARNAME,Y2D2,
     &                            NBOR_KNEXT,0,0,IERR)
!
              QPROJ_MASCARET=QPROJ_MASCARET+V2D1*H2D1*
     &             SQRT((X2D1-X2D2)**2+(Y2D1-Y2D2)**2)
            END IF
            IF (KNEXT == BOUNDARY%I_DEBFIN3(2)) EXIT
            K=KNEXT
          END DO
          VARNAME = 'MODLE.FLUX_BOUNDARIES'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        QPROJ_MASCARET,3,0,0,IERR)
        END SUBROUTINE T2D_COMPUTE_DATA_FOR_MASCARET_AVAL
!         
        SUBROUTINE T2D_COMPUTE_DATA_FOR_MASCARET_AVAL_3RD_BIEF(ID,IERR)
          INTEGER, INTENT(IN) :: ID
          INTEGER, INTENT(OUT) :: IERR
          INTEGER :: CPT2D
          INTEGER :: K,KNEXT
          DOUBLE PRECISION :: Z2DMIN
          DOUBLE PRECISION :: H2D1
          DOUBLE PRECISION :: V2D1
          DOUBLE PRECISION :: X2D1
          DOUBLE PRECISION :: X2D2
          DOUBLE PRECISION :: Y2D1
          DOUBLE PRECISION :: Y2D2
          INTEGER :: NBOR_K, NBOR_KNEXT
          DOUBLE PRECISION :: H_I, H_I2, ZF_I, U_I, V_I, U_I2, V_I2
          
          IF ( BOUNDARY%BOUNDARY3_EXIST) THEN
          HPROJ_MASCARET=0.D0
          IF (FLAG .NE. 1) THEN
            CPT2D=0
            Z2DMIN=1000.D0
            K=BOUNDARY%I_DEBFIN2(1)
            DO
              ! KNEXT = MESH%KP1BOR%I(K)
              VARNAME = 'MODEL.KP1BOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
              ! NBOR_K = MESH%NBOR%I(K)
              VARNAME = 'MODEL.NBOR'
              CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
              ! H%R(MESH%NBOR%I(K))
              VARNAME = 'MODEL.WATERDEPTH'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                            H_I,NBOR_K,0,0,IERR)
              ! ZF%R(MESH%NBOR%I(K))
              VARNAME = 'MODEL.BOTTOM_ELEVATION'
              CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                           ZF_I,NBOR_K,0,0,IERR)
              H2D1=H_I+ZF_I
              WRITE(LU,*) 'EXTRACT Z FOR POINT ', K, ', H:',
     &             H_I, ', ZF:', ZF_I,
     &              ', Z:', H2D1
              IF (H2D1 .LT. Z2DMIN) THEN
                Z2DMIN=H2D1
                CPT2D=K
              END IF
              IF (KNEXT == BOUNDARY%I_DEBFIN2(2)) EXIT
              K=KNEXT
            END DO
          END IF
          HPROJ_MASCARET=Z2DMIN
          ! NBOR_K = MESH%NBOR%I(CPT2D)
          VARNAME = 'MODEL.NBOR'
          CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,CPT2D,0,0,IERR)
          ! U_I = U%R(MESH%NBOR%I(CPT2D))
          VARNAME = 'MODEL.VELOCITYU'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        U_I,NBOR_K,0,0,IERR)
          ! V_I = V%R(MESH%NBOR%I(CPT2D))
          VARNAME = 'MODEL.VELOCITYV'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        V_I,NBOR_K,0,0,IERR)
          VPROJ_MASCARET=SQRT(U_I**2+V_I**2)
          QPROJ_MASCARET=0.D0
          K=BOUNDARY%I_DEBFIN2(1)
          DO
            ! KNEXT = MESH%KP1BOR%I(K)
            VARNAME = 'MODEL.KP1BOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,KNEXT,K,0,0,IERR)
            ! NBOR_I = MESH%NBOR%I(K)
            VARNAME = 'MODEL.NBOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_K,K,0,0,IERR)
            ! MESH%NBOR%I(KNEXT)
            VARNAME = 'MODEL.NBOR'
            CALL GET_INTEGER_T2D(ID,VARNAME,NBOR_KNEXT,
     &                           KNEXT,0,0,IERR)
            ! H%R(MESH%NBOR%I(K))
            VARNAME = 'MODEL.WATERDEPTH'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          H_I,NBOR_K,0,0,IERR)
            ! H%R(MESH%NBOR%I(KNEXT))
            VARNAME = 'MODEL.WATERDEPTH'
            CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                          H_I2,NBOR_KNEXT,0,0,IERR)
            H2D1=0.5D0*(H_I+H_I2)
            IF (H2D1 .GT. 0.D0) THEN
              ! U_I = U%R(MESH%NBOR%I(K)
              VARNAME = 'MODEL.VELOCITYU'
              CALL GET_DOUBLE_T2D(ID,VARNAME,U_I,
     &                            NBOR_K,0,0,IERR)
              ! U_I2 = U%R(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.VELOCITYU'
              CALL GET_DOUBLE_T2D(ID,VARNAME,U_I2,
     &                            NBOR_KNEXT,0,0,IERR)
              ! V_I = V%R(MESH%NBOR%I(K)
              VARNAME = 'MODEL.VELOCITYV'
              CALL GET_DOUBLE_T2D(ID,VARNAME,V_I,
     &                            NBOR_K,0,0,IERR)
              ! V_I2 = V%R(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.VELOCITYV'
              CALL GET_DOUBLE_T2D(ID,VARNAME,V_I2,
     &                            NBOR_KNEXT,0,0,IERR)
              V2D1=0.5D0*(SQRT(U_I**2+V_I**2)
     &                    +SQRT(U_I2**2+V_I2**2))
              ! X2D1 = X(MESH%NBOR%I(K)
              VARNAME = 'MODEL.X'
              CALL GET_DOUBLE_T2D(ID,VARNAME,X2D1,
     &                            NBOR_K,0,0,IERR)
              ! X2D2 = X(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.X'
              CALL GET_DOUBLE_T2D(ID,VARNAME,X2D2,
     &                            NBOR_KNEXT,0,0,IERR)
              ! Y2D1 = X(MESH%NBOR%I(K)
              VARNAME = 'MODEL.Y'
              CALL GET_DOUBLE_T2D(ID,VARNAME,Y2D1,
     &                            NBOR_K,0,0,IERR)
              ! Y2D2 = X(MESH%NBOR%I(KNEXT)
              VARNAME = 'MODEL.Y'
              CALL GET_DOUBLE_T2D(ID,VARNAME,Y2D2,
     &                            NBOR_KNEXT,0,0,IERR)
!
              QPROJ_MASCARET=QPROJ_MASCARET+V2D1*H2D1*
     &             SQRT((X2D1-X2D2)**2+(Y2D1-Y2D2)**2)
            END IF
            IF (KNEXT == BOUNDARY%I_DEBFIN2(2)) EXIT
            K=KNEXT
          END DO
          VARNAME = 'MODEL.FLUX_BOUNDARIES'
          CALL GET_DOUBLE_T2D(ID,VARNAME,
     &                        QPROJ_MASCARET,2,0,0,IERR)
          END IF
        END SUBROUTINE T2D_COMPUTE_DATA_FOR_MASCARET_AVAL_3RD_BIEF
      END PROGRAM
!                       *****************
                        SUBROUTINE CORPOR
!                       *****************
!
     *(POROS)
!
!***********************************************************************
! PROGICIEL : TELEMAC-2D 5.3          01/03/90    J-M HERVOUET
!***********************************************************************
!
!  USER SUBROUTINE CORPOR
!
!  FUNCTION  : MODIFICATION OF THE POROSITY OF ELEMENTS
!
!
!-----------------------------------------------------------------------
!  ARGUMENTS 
! .________________.____.______________________________________________
! |      NOM       |MODE|                   ROLE
! |________________|____|_______________________________________________
! |      POROS     |<-->| POROSITY TO BE MODIFIED.
! |________________|____|______________________________________________
! MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)
!-----------------------------------------------------------------------
!
! PROGRAMME APPELANT :
! PROGRAMMES APPELES : RIEN EN STANDARD
!
!***********************************************************************
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: POROS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION XSOM(4),YSOM(4),XX1,YY1
      INTEGER NSOM,IELEM
!
!-----------------------------------------------------------------------
!
!     EXAMPLE : POROSITY IS SET TO 0.5 ON A RECTANGLE
!
      NSOM = 4
      XSOM(1) = -50.D0
      XSOM(2) =  50.D0
      XSOM(3) =  50.D0
      XSOM(4) = -50.D0
      YSOM(1) =-21.D0
      YSOM(2) =-21.D0
      YSOM(3) = 21.D0
      YSOM(4) = 21.D0
!                                                                       
!-----------------------------------------------------------------------
!                                                                  
      CALL OS( 'X=C     ' , POROS , POROS , POROS , 1.D0 ) 
!                                                                       
!--------------------------------------------------------------
!
      DO IELEM = 1 , NELEM                                         
!                                                                            
        XX1 = (  X(IKLE%I(IELEM)          )+
     *           X(IKLE%I(IELEM+NELMAX)   )+
     *           X(IKLE%I(IELEM+2*NELMAX) ))/3.D0 
        YY1 = (  Y(IKLE%I(IELEM)          )+
     *           Y(IKLE%I(IELEM+NELMAX)   )+
     *           Y(IKLE%I(IELEM+2*NELMAX) ))/3.D0
!
        IF(INPOLY(XX1,YY1,XSOM,YSOM,NSOM)) THEN
          POROS%R(IELEM) = 0.5D0 * ( 1.D0 + ABS(XX1/50.D0) )
        ENDIF
!                                      
      ENDDO ! IELEM 
!
!-----------------------------------------------------------------------
!
      RETURN
      END

