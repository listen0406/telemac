!                   **********************
                    SUBROUTINE USER_ANAVEN
!                   **********************
!
!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!brief    USER SPECIFIES AN ANALYTICAL WIND
!+               (CAN BE VARIABLE IN TIME).
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| COMPUTATION TIME
!| DDC            |-->| DATE OF COMPUTATION BEGINNING
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D
!| UV             |<--| WIND VELOCITY ALONG X AT THE MESH POINTS
!| VV             |<--| WIND VELOCITY ALONG Y AT THE MESH POINTS
!| VX_CTE         |-->| WIND ALONG X (CONSTANT VALUE IN STEERING FILE)
!| VY_CTE         |-->| WIND ALONG Y (CONSTANT VALUE IN STEERING FILE)
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TOMAWAC, ONLY :  NPOIN2, AT    , DDC   ,
     &                                  VX_CTE, VY_CTE, X, Y,UV,VV
      USE INTERFACE_TOMAWAC, EX_USER_ANAVEN => USER_ANAVEN
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP
      
      
!***********************************************************************
!IMDC, ABR : DVARS FOR READING TIME SERIES
      INTEGER, SAVE :: FID
      INTEGER :: IERR
      CHARACTER (LEN=11) :: FILENAME = '../wind.txt'
      LOGICAL, SAVE :: FIRSTCALL = .TRUE.
      LOGICAL, SAVE :: USE_WIND
      DOUBLE PRECISION :: WEIGHTNEW, WEIGHTOLD, U ,V
      DOUBLE PRECISION, SAVE :: UOLD,UNEW,VOLD, VNEW, TOLD, TNEW



!************************************************************************      

!**************************************************************
!IMDC:ABR. READ TXT FILES


       IF (FIRSTCALL) THEN
         FIRSTCALL = .FALSE.

         ! MAKE NEW FILE NAME AND OPEN
         CALL GET_FREE_ID(FID)

         INQUIRE(FILE = FILENAME, EXIST = USE_WIND)

         IF (USE_WIND) THEN
           WRITE(LU,*) 'OPENING FILE ', FILENAME
           OPEN(FILE=FILENAME,UNIT=FID,IOSTAT=IERR,ACTION='READ')
           IF (IERR.NE.0) THEN
              WRITE(LU,*)   'ERROR ',IERR,' READING FILE ', FILENAME
              CALL PLANTE(1)
           ENDIF
           ! READ HEADER LINES
           READ(FID,*)
           READ(FID,*)

           ! READ DATA AT FIRST TIME STEP
           READ(FID,*,IOSTAT=IERR) TNEW, UNEW, VNEW
           IF (IERR.NE.0) THEN
              WRITE(LU,*)   'ERROR ',IERR,' READING DATA AT TIME ',AT
              CALL PLANTE(1)
           ENDIF
         ENDIF
      ENDIF

      ! READ DATA IN THE FILE UNTIL THE NEW TIME IS OBTAINED
      IF (USE_WIND) THEN
        DO WHILE (TNEW.LT.AT)
           !COPY DATA
           TOLD = TNEW
           UOLD = UNEW
           VOLD = VNEW
           ! READ NEW DATA
           READ(FID,*,IOSTAT=IERR) TNEW, UNEW, VNEW
           IF (IERR.GT.0) THEN
             ! ILLEGAL INPUT
              WRITE(LU,*)   'ERROR ',IERR,' READING DATA AT TIME ',AT
              CALL PLANTE(1)
           ELSEIF (IERR.LT.0) THEN
             ! END OF FILE REACHED
             WRITE(LU,*)   'WARNING ',IERR,' ENDOF FILE AT TIME ',AT
             WRITE(LU,*)   'ALL VALUES WILL BE EXTRAPOLATED'
             TNEW = TOLD
             UNEW = UOLD
             VNEW = VOLD
             EXIT
           ENDIF
        ENDDO
  
        ! INTERPOLATE DATA IN TIME
        IF (TNEW.GT.TOLD) THEN
          WEIGHTOLD = (TNEW-AT)/(TNEW-TOLD)
          WEIGHTNEW = (AT-TOLD)/(TNEW-TOLD)
        ELSE
          WEIGHTOLD = 0.0D0
          WEIGHTNEW = 1.0D0
        ENDIF
  
        U  = WEIGHTOLD*UOLD    +  WEIGHTNEW*UNEW
        V  = WEIGHTOLD*vOLD    +  WEIGHTNEW*VNEW
  
  
!**************************************************************


!
!     STANDARD CASE (CONSTANT VALUES IN THE STEERING FILE)
!
        DO IP=1,NPOIN2
          UV(IP)=U
          VV(IP)=V
        ENDDO
      ENDIF
!
!     EXAMPLE IF COUPLING WITH TELEMAC-2D
!     READING TOMAWAC WIND IN TELEMAC-2D SHOULD BE POSSIBLE ALSO
!
!     DO IP=1,NPOIN2
!       UV(IP)=WINDX%R(IP)
!       VV(IP)=WINDY%R(IP)
!     ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
