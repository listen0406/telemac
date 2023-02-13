!                    *****************
                     SUBROUTINE BORD_GEN
!                    *****************
!
     &(TIME,NFRLIQ,NPLAN,NPTFR,NPTFR3,MESH,NTRAC,ZF,NPOIN,
     & UBORL,VBORL, HBOR, TABORL, FID, DEBUG, TEND)
!
!***********************************************************************
! TELEMAC3D   V7P1
!***********************************************************************
!
!brief    SPECIFIC BOUNDARY CONDITIONS FROM TXT FILE.
!
!note     1) FOR PRESCRIBED BOUNDARIES OF POINT BEING BOTH LATERAL
!+            AND BOTTOM : USE LATERAL ARRAYS.
!+
!+     2) FOR TYPES OF BOUNDARY CONDITIONS : USE SUBROUTINE LIMI3D.
!+
!+     3) SEDIMENT IS THE LAST TRACER.
!
!warning  DOES NOT WORK WITH QUASI BUBBLE ELEMENTS (IEL = 13). 
!         IN THAT CASE, THE NUMBER OF POINTS DOUBLES IN SOME MAGIC WAY
!
!history  WA BREUGEM (IMDC)
!+        09/06/2016
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT             |-->| CURRENT TIME STEP NUMBER
!| NFRLIQ         |-->| NUMBER OF LIQUID BOUNDARIES
!| TIME           |-->| TIME OF TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     TIME AND ENTET ARE AT AND INFOGR (NOW IN DECLARATIONS_TELEMAC3D)
      DOUBLE PRECISION, INTENT(IN)    :: TIME, TEND
      INTEGER         , INTENT(IN)    :: NFRLIQ
      INTEGER         , INTENT(IN)    :: NPLAN
      INTEGER         , INTENT(IN)    :: NTRAC
      INTEGER         , INTENT(IN)    :: NPOIN
      INTEGER         , INTENT(IN)    :: NPTFR,NPTFR3
      INTEGER         , INTENT(IN)    :: FID
      INTEGER         , INTENT(IN)    :: DEBUG
      DOUBLE PRECISION  , INTENT(IN)    :: ZF(NPOIN)
      DOUBLE PRECISION  , INTENT(INOUT)  :: UBORL(NPTFR3)
      DOUBLE PRECISION , INTENT(INOUT)   :: VBORL(NPTFR3)
      DOUBLE PRECISION  , INTENT(INOUT) :: HBOR(NPTFR)
      TYPE (BIEF_OBJ)   , INTENT(INOUT) :: TABORL
      TYPE (BIEF_MESH)  , INTENT(IN)    :: MESH

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!


!-----------------------------------------------------------------------
! IMDC ADDITION

      LOGICAL, SAVE :: FIRST_CALL = .TRUE.
      LOGICAL, SAVE :: IS_OBC = .TRUE.
      LOGICAL, SAVE :: ISQ = .FALSE.
      LOGICAL, SAVE :: IS3D
      INTEGER :: I, K, N, R, ITRAC, DUMMY
!     EXTRA DATA FOR READING BOUNDARY CONDITIONS
      DOUBLE PRECISION, SAVE :: TIME_FILE_OLD, TIME_FILE_NEW
      DOUBLE PRECISION :: UINT, VINT, TIMEFAC, TINT
      LOGICAL :: READNEXT
      DOUBLE PRECISION, SAVE :: MEMFAC
      
      INTEGER :: FILEPOS
      INTEGER :: ILINES
      INTEGER, SAVE :: TIME_END_FILE

      INTEGER, SAVE :: NRVELBC, NRVELBC3

      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:), SAVE :: U_FILE_OLD,
     &V_FILE_OLD, H_FILE_OLD

      INTEGER, ALLOCATABLE, DIMENSION(:) :: OBCPOINTS
      INTEGER, ALLOCATABLE, DIMENSION(:), SAVE :: OBCINDEX

      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:), SAVE :: U_FILE_NEW,
     &V_FILE_NEW, H_FILE_NEW
      INTEGER :: ERROR_ALLOC

      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:), SAVE :: T_FILE_OLD,
     &T_FILE_NEW

      INTEGER :: IJK, NP,  IERR
      CHARACTER(LEN=9) :: HEADER
      DOUBLE PRECISION, PARAMETER :: HMIN = 0.5D0

!  END IMDC ADDITION

!
      IF (.NOT. IS_OBC) THEN
         GOTO 100
      ENDIF
      IF(FIRST_CALL) THEN
         FIRST_CALL = .FALSE.
! READ FIRST LINE TO CHECK THE FORMAT
         READ(FID,*,IOSTAT=IERR)  HEADER
         IF (IERR.NE.0) THEN
            WRITE (LU,*) 'ERROR ', IERR ,' READING  HEADER'
            CALL PLANTE(1)
         ENDIF
         IF (HEADER(1:7) .EQ. 'OBCFILE') THEN
             IF (HEADER(8:9) .EQ.'3D') THEN
                IS3D = .TRUE.
                WRITE (LU,*) 'READING 3D OBC DATA'
                MEMFAC = 1.0D0
             ELSE
                IS3D = .FALSE.
                WRITE (LU,*) 'READING 2D OBC DATA'
                MEMFAC = 0.0D0
                IF (HEADER(8:8) .EQ.'Q') THEN
                  ISQ = .TRUE.
                  WRITE (LU,*) 'RECEIVING DISCHARGE DATA'
                ELSE
                  WRITE (LU,*) 'RECEIVING VELOCITY DATA'
                  ISQ = .FALSE.
                ENDIF 
             ENDIF
         ELSE
            BACKSPACE(FID)
            IS_OBC = .FALSE.
            WRITE (LU,*) 'HELLO ROHIT'
            WRITE (LU,*) 'HOW ARE YOU TODAY?'
            WRITE (LU,*) ''            
            WRITE (LU,*) 'WARNING: FID IS NOT AN OBC FILE'
            WRITE (LU,*) 'MAYBE YOU FORGOT TO PUT OBCFILE'

            GOTO 100
         ENDIF

!

!----------------------------------------------------------
!IMDC ADDITION
!

      TIME_FILE_OLD = 0.0D0
      TIME_FILE_NEW = 0.0D0

      READ(FID,*,IOSTAT=IERR)  NRVELBC
      IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  NR OF OBC POINTS'
         CALL PLANTE(1)
      ENDIF


!    ALLOCATING ARRAYS
      NRVELBC3 = MERGE(NRVELBC*NPLAN,NRVELBC,IS3D)
      ALLOCATE(OBCPOINTS(NRVELBC),STAT=ERROR_ALLOC)
      ALLOCATE(OBCINDEX(NRVELBC) ,STAT=ERROR_ALLOC)
      ALLOCATE(H_FILE_NEW(NRVELBC),STAT=ERROR_ALLOC)
      ALLOCATE(H_FILE_OLD(NRVELBC),STAT=ERROR_ALLOC)
      ALLOCATE(U_FILE_NEW(NRVELBC3),STAT=ERROR_ALLOC)
      ALLOCATE(V_FILE_NEW(NRVELBC3),STAT=ERROR_ALLOC)
      ALLOCATE(U_FILE_OLD(NRVELBC3),STAT=ERROR_ALLOC)
      ALLOCATE(V_FILE_OLD(NRVELBC3),STAT=ERROR_ALLOC)

      IF(NTRAC.GT.0) THEN
           ALLOCATE(T_FILE_OLD(NRVELBC3,NTRAC),STAT=ERROR_ALLOC)
           ALLOCATE(T_FILE_NEW(NRVELBC3,NTRAC),STAT=ERROR_ALLOC)
           T_FILE_OLD = 0.0D0
           T_FILE_NEW = 0.0D0
      ENDIF
      OBCPOINTS  = 0
      OBCINDEX   = 0
      U_FILE_NEW = 0.0D0
      V_FILE_NEW = 0.0D0
      H_FILE_NEW = 0.0D0

      U_FILE_OLD = 0.0D0
      V_FILE_OLD = 0.0D0
      H_FILE_OLD = 0.0D0

!    PROCESSING DATA AT FIRST TIME STEP
      IF (DEBUG.GT.0)     THEN
       WRITE(LU,*) 'TIME=' ,TIME
       WRITE(LU,*) 'NRVELBC='  , NRVELBC
       WRITE(LU,*) 'NRVELBC3='  , NRVELBC3
      ENDIF

       READ(FID,*,IOSTAT=IERR)  OBCPOINTS
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING OBC POINTS'
         CALL PLANTE(1)
      ENDIF


      ! PROCESSING LOACTION OF OPEN BOUNDARIES (WILL BE NECESSARY IN PARALLEL)
       DO N=1,NRVELBC
          DO R=1,NPTFR
             ! USING GLOBAL ARRAY FOR PARALLEL CALCULATIONS
             IF (NCSIZE.GT.1) THEN
                IF (OBCPOINTS(N).EQ.MESH%KNOLG%I(MESH%NBOR%I(R)))THEN
                    OBCINDEX(N) = R
                ENDIF
             ELSE
                 ! USING LOCAL ARRAY FOR SCALAR CALCULATIONS
                IF (OBCPOINTS(N).EQ.MESH%NBOR%I(R)) THEN
                    OBCINDEX(N) = R
                ENDIF
             ENDIF
          ENDDO
       ENDDO

       IF (DEBUG.GT.0) WRITE(LU,*) 'OBCINDEX=' ,OBCINDEX

       READ(FID,*,IOSTAT=IERR)  TIME_FILE_OLD
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  TIME'
         CALL PLANTE(1)
       ENDIF

       READ(FID,*,IOSTAT=IERR)  H_FILE_OLD
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  WATER LEVEL'
         CALL PLANTE(1)
       ENDIF

       READ(FID,*,IOSTAT=IERR)  U_FILE_OLD
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  U-VELOCITY'
         CALL PLANTE(1)
       ENDIF

       READ(FID,*,IOSTAT=IERR)  V_FILE_OLD
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  V-VELOCITY'
         CALL PLANTE(1)
       ENDIF

       IF(NTRAC.GT.0) THEN
           DO I = 1,NTRAC
               READ(FID,*,IOSTAT=IERR) T_FILE_OLD (:,I)
               IF (IERR.NE.0) THEN
                  WRITE (LU,*) 'ERROR ', IERR ,' READING  TRACER ',I
                  CALL PLANTE(1)
               ENDIF
           ENDDO
       ENDIF
       

       ! CHECK THE DATA FILE. ONLY ON MASTER
       ! 
       
       CALL P_SYNC
       
       IF (IPID.EQ.0) THEN

           READNEXT =  .TRUE.
           TIME_FILE_NEW = TIME_FILE_OLD
           FILEPOS = 0
           DO WHILE (READNEXT)
              READ(FID,*,IOSTAT=IERR)  TIME_FILE_NEW
               IF (IERR.GT.0) THEN
                 WRITE (LU,*) 'ERROR ', IERR ,' READING  TIME AT ',
     &              TIME_FILE_NEW
                 CALL PLANTE(1)
               ELSEIF (IERR.LT.0) THEN
                 WRITE (LU,*) 'WARNING ', IERR ,' READING  TIME AT ',
     &              TIME_FILE_NEW
                 WRITE (LU,*) 'CYCLIC READING IS USED'
                 EXIT
               ENDIF
               FILEPOS  = FILEPOS + 1

               READNEXT =  (TIME_FILE_NEW.LT.TEND)
               WRITE (LU,*) 'CHECKING T: ', TIME_FILE_NEW,
     &                      ' OUT OF ', TEND

               IF (DEBUG.GT.0) WRITE(LU,*) 'TIME_FILE_NEW', 
     &                                       TIME_FILE_NEW

               READ(FID,*,IOSTAT=IERR)  H_FILE_NEW
               IF (IERR.NE.0) THEN
                 WRITE (LU,*) 'ERROR ', IERR ,
     &             ' READING  WATER LEVEL AT ', TIME_FILE_NEW
                 CALL PLANTE(1)
               ENDIF
               FILEPOS  = FILEPOS + NRVELBC

               READ(FID,*,IOSTAT=IERR)  U_FILE_NEW
               IF (IERR.NE.0) THEN
                 WRITE (LU,*) 'ERROR ',IERR ,' READING  U-VELOCITY AT ',
     &            TIME_FILE_NEW
                 CALL PLANTE(1)
               ENDIF
               FILEPOS  = FILEPOS + NRVELBC3

               READ(FID,*,IOSTAT=IERR)  V_FILE_NEW
               IF (IERR.NE.0) THEN
                 WRITE (LU,*) 'ERROR ',IERR ,' READING  V-VELOCITY AT ',
     &            TIME_FILE_NEW
                 CALL PLANTE(1)
               ENDIF
               FILEPOS  = FILEPOS + NRVELBC3

               IF(NTRAC.GT.0) THEN
                   DO I = 1,NTRAC
                       READ(FID,*,IOSTAT=IERR) T_FILE_NEW (:,I)
                       IF (IERR.NE.0) THEN
                          WRITE (LU,*) 'ERROR ',IERR,' READING  TRACER '
     &                     ,I, ' AT ', TIME_FILE_NEW
                          CALL PLANTE(1)
                       ENDIF
                       FILEPOS  = FILEPOS + NRVELBC3
                   ENDDO
               ENDIF
           ENDDO
           REWIND(FID,IOSTAT=IERR)
           IF (IERR.NE.0) THEN
                WRITE (LU,*) 'ERROR ', IERR ,' REWINDING '
     &                     ,I
                CALL PLANTE(1)
           ENDIF

           ! REOPEN AND GO BACK TO ORIGINAL POSITION.

           READ(FID,*,IOSTAT=IERR)  HEADER
           IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ', IERR ,' READING  NR OF OBC POINTS'
             CALL PLANTE(1)
           ENDIF
           READ(FID,*,IOSTAT=IERR)  NRVELBC
           IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ', IERR ,' READING  NR OF OBC POINTS'
             CALL PLANTE(1)
           ENDIF
           READ(FID,*,IOSTAT=IERR)  OBCPOINTS
           IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ', IERR ,' READING OBC POINTS'
             CALL PLANTE(1)
           ENDIF
       
      ENDIF
       
       CALL P_SYNC

       READ(FID,*,IOSTAT=IERR)  TIME_FILE_NEW
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  TIME'
         CALL PLANTE(1)
       ENDIF

       IF (DEBUG.GT.0) WRITE(LU,*) 'TIME_FILE_NEW', TIME_FILE_NEW

       READ(FID,*,IOSTAT=IERR)  H_FILE_NEW
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  WATER LEVEL'
         CALL PLANTE(1)
       ENDIF

       READ(FID,*,IOSTAT=IERR)  U_FILE_NEW
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  U-VELOCITY'
         CALL PLANTE(1)
       ENDIF

       READ(FID,*,IOSTAT=IERR)  V_FILE_NEW
       IF (IERR.NE.0) THEN
         WRITE (LU,*) 'ERROR ', IERR ,' READING  V-VELOCITY'
         CALL PLANTE(1)
       ENDIF

       IF(NTRAC.GT.0) THEN
           DO I = 1,NTRAC
               READ(FID,*,IOSTAT=IERR) T_FILE_NEW (:,I)
               IF (IERR.NE.0) THEN
                  WRITE (LU,*) 'ERROR ', IERR ,' READING  TRACER ',I
                  CALL PLANTE(1)
               ENDIF
           ENDDO
       ENDIF       

       DEALLOCATE(OBCPOINTS)
       
      ENDIF

 !    PROCESSING DATA AT EVERY TIME STEP

 ! CHECK WHETER NEW DATA MUST BE READ
       READNEXT =  .FALSE.
       IF (TIME_FILE_NEW.LT.TIME) THEN
              READNEXT = .TRUE.
       ENDIF
       
       
      IF (DEBUG.GT.0) THEN
          WRITE(LU,*) 'READNEXT' ,READNEXT
          WRITE(LU,*) 'TIME OLD' ,TIME_FILE_OLD
          WRITE(LU,*) 'TIME NEW' ,TIME_FILE_NEW
          WRITE(LU,*) 'H OLD' ,H_FILE_OLD 
          WRITE(LU,*) 'H NEW' ,H_FILE_NEW
          WRITE(LU,*) 'U OLD' ,U_FILE_OLD
          WRITE(LU,*) 'U NEW' ,U_FILE_NEW
          WRITE(LU,*) 'V OLD' ,V_FILE_OLD
          WRITE(LU,*) 'V NEW' ,V_FILE_NEW
          
          IF(NTRAC.GT.0) THEN
             WRITE(LU,*) 'NTRAC' , NTRAC
             DO ITRAC=1,NTRAC
                WRITE(LU,*) 'T OLD' , ITRAC,' ',T_FILE_OLD(:,ITRAC)
                WRITE(LU,*) 'T NEW' , ITRAC,' ',T_FILE_NEW(:,ITRAC)
             ENDDO
          ENDIF
       ENDIF
       

       DO WHILE  (READNEXT)

          TIME_FILE_OLD = TIME_FILE_NEW
          H_FILE_OLD = H_FILE_NEW
          U_FILE_OLD = U_FILE_NEW
          V_FILE_OLD = V_FILE_NEW

!**********CYCLIC READ OF AN OBCFILE
          READ(FID,*,IOSTAT=IERR)  TIME_FILE_NEW
          IF (IERR.GT.0) THEN
             WRITE (LU,*) 'ERROR ',IERR,' READING TIME'
             CALL PLANTE(1)
          ELSE IF (IERR.LT.0) THEN
		     REWIND(FID,IOSTAT=IERR)
             IF (IERR.NE.0) THEN
                WRITE (LU,*) 'ERROR ', IERR ,' REWINDING ',I
                CALL PLANTE(1)
             ENDIF
             DO ILINES=1,7+NTRAC
                 READ(FID,*)
             ENDDO
             READ(FID,*,IOSTAT=IERR)  TIME_FILE_NEW
			 TIME_END_FILE = NINT(TIME_FILE_OLD)
          ENDIF
!*********END CYCLIC READ

          TIME_FILE_NEW = TIME_FILE_NEW + TIME_END_FILE
          READ(FID,*,IOSTAT=IERR)  H_FILE_NEW
          IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ',IERR,' READING WATER LEVELS'
             CALL PLANTE(1)
          ENDIF
          READ(FID,*,IOSTAT=IERR)  U_FILE_NEW
          IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ',IERR,' READING U VELOCITY'
             CALL PLANTE(1)
          ENDIF

          READ(FID,*,IOSTAT=IERR)  V_FILE_NEW
          IF (IERR.NE.0) THEN
             WRITE (LU,*) 'ERROR ',IERR,' READING V VELOCITY'
             CALL PLANTE(1)
          ENDIF

          IF(NTRAC.GT.0) THEN
             DO ITRAC=1,NTRAC
                READ(FID,*,IOSTAT=IERR)  T_FILE_NEW(:,ITRAC)
                IF (IERR.NE.0) THEN
                   WRITE (LU,*) 'ERROR ',IERR,' READING  TRACER ',ITRAC
                   CALL PLANTE(1)
                ENDIF
             ENDDO
          ENDIF

          IF (TIME_FILE_NEW.GT.TIME) THEN
             READNEXT = .FALSE.
          ENDIF

       ENDDO

      IF (DEBUG.GT.0) THEN
          WRITE(LU,*) 'READNEXT' ,READNEXT
          WRITE(LU,*) 'TIME OLD' ,TIME_FILE_OLD
          WRITE(LU,*) 'TIME NEW' ,TIME_FILE_NEW
          WRITE(LU,*) 'H OLD' ,H_FILE_OLD 
          WRITE(LU,*) 'H NEW' ,H_FILE_NEW
          WRITE(LU,*) 'U OLD' ,U_FILE_OLD
          WRITE(LU,*) 'U NEW' ,U_FILE_NEW
          WRITE(LU,*) 'V OLD' ,V_FILE_OLD
          WRITE(LU,*) 'V OLD' ,V_FILE_NEW
          
          IF(NTRAC.GT.0) THEN
             WRITE(LU,*) 'NTRAC' , NTRAC
             DO ITRAC=1,NTRAC
                WRITE(LU,*) 'T OLD' , ITRAC,' ',T_FILE_OLD(:,ITRAC)
                WRITE(LU,*) 'T NEW' , ITRAC,' ',T_FILE_NEW(:,ITRAC)
             ENDDO
          ENDIF
       ENDIF       

      ! APPLY TO BOUNDARY LOCATIONS

      ! LINEAR INTERPOLATION IN TIME
      TIMEFAC = (TIME-TIME_FILE_OLD)/(TIME_FILE_NEW-TIME_FILE_OLD)


      IF (DEBUG.GT.0) WRITE(LU,*) 'TIME FAC' ,TIMEFAC


! APPLY TO ALL WL BOUNDARIES IN THE LIST
      DO  R=1,NRVELBC
          ! LOOKUP THE NUMBER OF THE INDEX
          K = OBCINDEX(R)
          IF (K.GT.0) THEN
             N = MESH%NBOR%I(K)          
             ! LINEAR INTERPOLATION IN TIME
             HBOR(K) = H_FILE_OLD(R) + TIMEFAC*
     &       (H_FILE_NEW(R) - H_FILE_OLD(R))
     &        - ZF(N) + MEMFAC*(HBOR(K)+ZF(N))
          ENDIF
      ENDDO


! APPLY TO ALL VELOCITY BOUDNARIES
      IF (IS3D) THEN
          DO N=1,NRVELBC
          ! LOOKUP THE NUMBER OF THE INDEX
              K = OBCINDEX(N)
              IF (K.GT.0) THEN
                DO NP=1,NPLAN
                  I   = (NP-1)*NRVELBC + N 
                  IJK = (NP-1)*NPTFR + K                
                ! INTERPOLATION IN TIME
                  UBORL(IJK) =  U_FILE_OLD(I) + TIMEFAC *
     &              (U_FILE_NEW(I) - U_FILE_OLD(I)) + MEMFAC*UBORL(IJK)
                  VBORL(IJK) = V_FILE_OLD(I) + TIMEFAC *
     &              (V_FILE_NEW(I) - V_FILE_OLD(I)) + MEMFAC*VBORL(IJK)
                ENDDO
              ENDIF
          ENDDO
      ELSE
          DO N=1,NRVELBC
          ! LOOKUP THE NUMBER OF THE INDEX
              K = OBCINDEX(N)
              IF (K.GT.0) THEN
                ! INTERPOLATION IN TIME
                 UINT =  U_FILE_OLD(N) + TIMEFAC *
     &            (U_FILE_NEW(N) - U_FILE_OLD(N))
                 VINT = V_FILE_OLD(N) + TIMEFAC *
     &            (V_FILE_NEW(N) - V_FILE_OLD(N))
                IF (ISQ) THEN
                   !CONVERT SPECIFIC DISCHARGE TO VELOCITY AT THE
                   !BOUNDARY
                   UINT = UINT/MAX(HBOR(K),HMIN)
                   VINT = VINT/MAX(HBOR(K),HMIN)
                ENDIF
                ! APPLY TO ALL BOUNDARIES
                ! TODO: LOGARITMIC PROFILE
                DO NP=1,NPLAN
                  IJK=(NP-1)*NPTFR+K
                  UBORL(IJK) = UINT
                  VBORL(IJK) = VINT
                ENDDO
              ENDIF
          ENDDO
      ENDIF

      IF(NTRAC.GT.0) THEN
        ! LOOP OVER ALL TRACERS
        DO ITRAC =1, NTRAC
           IF (IS3D) THEN
               DO N=1,NRVELBC
                  ! LOOKUP THE NUMBER OF THE INDEX
                  K = OBCINDEX(N)
                  IF (K.GT.0) THEN
                    ! INTERPOLATION IN TIME
                    DO NP=1,NPLAN
                    ! APPLY TO ALL BOUNDARIES
                      IJK = (NP-1)*NPTFR + K
                      I   = (NP-1)*NRVELBC + N
                      TABORL%ADR(ITRAC)%P%R(IJK) = T_FILE_OLD(I,ITRAC) + 
     &                TIMEFAC *(T_FILE_NEW(I,ITRAC)-T_FILE_OLD(I,ITRAC))
                    ENDDO
                   ENDIF
               ENDDO
           ELSE
               DO N=1,NRVELBC
                  ! LOOKUP THE NUMBER OF THE INDEX
                  K = OBCINDEX(N)
                  IF (K.GT.0) THEN
                    ! INTERPOLATION IN TIME
                    TINT =  T_FILE_OLD(N,ITRAC) + TIMEFAC *
     &                (T_FILE_NEW(N,ITRAC) - T_FILE_OLD(N,ITRAC))
                    ! APPLY TO ALL BOUNDARIES
                    DO NP=1,NPLAN
                      IJK=(NP-1)*NPTFR+K
                      TABORL%ADR(ITRAC)%P%R(IJK) = TINT
                    ENDDO
                  ENDIF
               ENDDO
           ENDIF    
        ENDDO   
      ENDIF
      
     

      IF (DEBUG.GT.0) THEN
          IF (OBCINDEX(1).GT.0) THEN
             WRITE(LU,*) 'HBOR' , HBOR(OBCINDEX(1))
             WRITE(LU,*) 'UBOR' , UBORL(OBCINDEX(1))
             WRITE(LU,*) 'VBOR' , VBORL(OBCINDEX(1))
             IF (NTRAC.GT.0) THEN
                WRITE(LU,*) 'TABOR' , TABORL%ADR(1)%P%R(OBCINDEX(1))
             ENDIF
          ENDIF
      ENDIF
      
c      write (lu,*)
c     &'****************************************************************'  
c      write (lu,*) 'obcindex: ',obcindex
c      write (lu,*)
c     &'----------------------------------------------------------------'  
c      !write (lu,*) 'hborl: ',hBOR
c      do i=1,nrvelbc
c        if (obcindex(i).gt.0) write (lu,*) 'hbor: ',i, hbor(obcindex(i))
c      enddo
c      write (lu,*)
c     &'----------------------------------------------------------------'  
c      !write (lu,*) 'uborl: ',UBORL
c      do i=1,nrvelbc
c        if (obcindex(i).gt.0) then
c          do j=1,nplan
c             write (lu,*) 'ubor: ',i,j,uborl(obcindex(i)+nptfr*(j-1))
c          enddo
c        endif   
c      enddo
c      write (lu,*)
c     &'----------------------------------------------------------------'  
c      !write (lu,*) 'vborl: ',vBORL
c      do i=1,nrvelbc
c        if (obcindex(i).gt.0) then
c          do j=1,nplan
c             write (lu,*) 'vbor: ',i,j,vborl(obcindex(i)+nptfr*(j-1))
c          enddo
c        endif  
c      enddo
      
c      write (lu,*)
c     &'----------------------------------------------------------------'        
c      do itrac = 1,ntrac
c      do i=1,nrvelbc
c        if (obcindex(i).gt.0)  then
c            do j=1,nplan
c              write (lu,*) 'tabor: ',i,j,
c     &         taborl%adr(itrac)%p%r(obcindex(i)+nptfr*(j-1))
c            enddo
c        endif
c      enddo

c      !write (lu,*) 'tabor: ',itrac
c      !write (lu,*) taborl%adr(itrac)%p%r
c      write (lu,*)
c     &'----------------------------------------------------------------'  
c      enddo




! END IMDC ADDITION

!
!-----------------------------------------------------------------------
!
100   RETURN
      END

