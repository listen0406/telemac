!#######################################################################
                        SUBROUTINE FDISS3D
     &  (FDX, FDY, NPOIN2, XK, NDIRE, FS,NF)
!  SURFACE STRESS DUE TO DEPTH INDUCED WAVE BREAKING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FS             |-->| VARIANCE DENSITY DIRECTIONAL SPECTRUM
!| FDX            |<--| SURFACE STRESS ALONG X
!| FDY            |<--| SURFACE STRESS ALONG Y 
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| XK             |-->| DISCRETIZED WAVE NUMBER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      USE BIEF
      USE DECLARATIONS_TOMAWAC, ONLY: FREQ, DFREQ, SINTET, COSTET, 
     &                                DEUPI, DISSIP_BREAK,
     &                                TRA40,TRA41,STRA42,GRAVIT,
     &                                SURF_ROL,BETA_S_SURFROL
      USE SURFACE_ROLLER,       ONLY: DISSIP_ROL,CROL,COS_DIR,SIN_DIR
      USE INTERFACE_TOMAWAC, EX_FDISS3D => FDISS3D
    
      IMPLICIT NONE
      
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN) :: NPOIN2, NDIRE,NF
      DOUBLE PRECISION, INTENT(IN) :: FS(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN) :: XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: FDX(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: FDY(NPOIN2)  

!     """""""""""""""""
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  JP    , JF    , IP
      DOUBLE PRECISION SIGMA
      DOUBLE PRECISION DTETAR, AUX1
      DOUBLE PRECISION, POINTER :: TMP(:),TMPX(:),TMPY(:)
      DOUBLE PRECISION, PARAMETER :: EPS =1.D-9
      
      
      IF (NF*NDIRE.LT.3) THEN
        WRITE(LU,*) 'NOT ENOUGH MEMORY IN FDISS3D'
        CALL PLANTE(1)
      ENDIF
      TMP =>TRA40(1:NPOIN2)
      TMPX=>TRA41(1:NPOIN2)
      TMPY=>STRA42%R(1:NPOIN2)
!
      !INCLUDE EFFECT SURFACE ROLLERS
      !DIVISION BY GRAVITY IS NEEDED, 
      !BECAUSE OF MULTLIPICATION IN BORD3D
      !DISSIP_ROL IS POSITIVE. THEREFORE THE MINUS     
      IF (SURF_ROL) THEN
        DO IP = 1,NPOIN2
          AUX1 = -1.D0/MAX(CROL(IP)*GRAVIT,EPS)
          FDX(IP)=DISSIP_ROL%R(IP)*AUX1*SIN_DIR(IP)
          FDY(IP)=DISSIP_ROL%R(IP)*AUX1*COS_DIR(IP)
        ENDDO   
      ELSE

        DTETAR=DEUPI/DBLE(NDIRE)
        DO IP=1,NPOIN2
          TMPX(IP) = 0.D0
          TMPY(IP) = 0.D0
          TMP (IP) = 0.D0
        ENDDO
        !DETERMINE SPECTRAL WEIGHTING FACTORS
        DO JF=1,NF
          SIGMA=DEUPI*FREQ(JF)
          AUX1=DFREQ(JF)*DTETAR
          DO JP=1,NDIRE
            DO IP=1,NPOIN2
              TMPX(IP)=TMPX(IP)+(XK(IP,JF)/SIGMA)*SINTET(JP)*
     &            FS(IP,JP,JF)*AUX1
              TMPY(IP)=TMPY(IP)+(XK(IP,JF)/SIGMA)*COSTET(JP)*
     &            FS(IP,JP,JF)*AUX1
              TMP(IP) =TMP(IP)+FS(IP,JP,JF)*AUX1
            ENDDO
          ENDDO
        ENDDO
        !CALCULATE THE FORCE
        !MAY THE FORCE BE WITH YOU
        !DISSIP_BREAK IS NEGATIVE
        DO IP=1,NPOIN2
          FDX(IP)=TMPX(IP)*DISSIP_BREAK%R(IP)/
     &     MAX(TMP(IP),EPS)
          FDY(IP)=TMPY(IP)*DISSIP_BREAK%R(IP)/
     &     MAX(TMP(IP),EPS)
        ENDDO      
      ENDIF

      RETURN
      END


