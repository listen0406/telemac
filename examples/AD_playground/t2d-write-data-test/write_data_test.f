      SUBROUTINE AD_TELEMAC2D_END
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2d
!      USE DECLARATIONS_SISYPHE
      USE INTERFACE_HERMES
      IMPLICIT NONE
      INTEGER :: I, i1, i2, ierr, LTT, record
      LOGICAL :: firstvar = .FALSE.

!!!
!!!      JR: initialise write-time-step-counter
!!!           First (initial) state is record 0 !!!!
         record = -1
!!!
!!!   JR: loop over all timesteps, who has to be written is selected 
!!!       by bief_desimp via LEOPRD
!!!
      DO i=0, NIT, 1
!!!
!!!      JR: setting AT and LT correctly seems to be neccessary
!!!
         AT = i*DT
         LT = i
!!!
!!!      JR: Check if here ist something to write  
!!!           logic as in bief_desimp.f line 106 ff
!!!
         LTT=(LT/LEOPRD)*LEOPRD
         IF(LT.NE.0) THEN
            IF( LT.NE.LTT .OR. LT.LT.PTINIG ) CYCLE
         END IF
!!!
!!!      JR: increase write-time-step-counter
!!!
         record = record+1
!!!
!!!      JR: dummy data modification
!!!
         PRIVE%ADR(1)%P%R = (/ (REAL(i1*(1+LT))*NPOIN/REAL(NPOIN),i1=1,NPOIN)/)
         PRIVE%ADR(2)%P%R = (/ (SIN(REAL(i1*LT)*NPOIN/REAL(NPOIN)),i1=1,NPOIN)/)
         PRIVE%ADR(3)%P%R = NIT-LT
         PRIVE%ADR(4)%P%R = 1000*LT
!!!
!!!      JR: write to file finally via HERMES routine ADD_DATA
!!!         Thanks to Yoann!
!!!   
         DO I1 = 1, 4
!!!         JR : Compute index of variable to find name
!!!               comes from point_telemac2d.f 
!!!               search for
!!!                 COMPUTES THE BLOCK WHICH CONNECTS A VARIABLE NAME
            I2 = 22 + I1
!!!
!!!         JR: check for first var writing
!!!
            firstvar = I2 .EQ. 1
!!!
!!!         JR: debug stuff
!!!
            PRINT *, 'LT : ', LT, 'record : ',record,'I2 : ',I2, 
     $           '  NAME :' , TEXTE(i2),  
     $           '   Norm: ', SQRT(SUM(PRIVE%ADR(I1)%P%R**2))
            PRINT *,'  ADD_DATA(',T2D_FILES(T2DRES)%FMT,',',
     $           T2D_FILES(T2DRES)%LU,',',
     $           TEXTE(I2),',', AT,',', record,',', firstvar,',', 
     $           '...',',',NPOIN,',ierr)'
!            IF ( LT.EQ.NIT/2 .AND. I1.EQ.2 ) 
!     $           PRIVE%ADR(I1)%P%R(113) = PRIVE%ADR(I1)%P%R(113)+1234.D0
!!!
!!!         JR: do the wrtiting now
!!!
            CALL ADD_DATA(T2D_FILES(T2DRES)%FMT, 
     $           T2D_FILES(T2DRES)%LU,
     $           TEXTE(I2), AT, record, firstvar, 
     $           PRIVE%ADR(I1)%P%R,NPOIN,ierr)
            PRINT *,'   IERR ', ierr
         END DO
         PRINT *,'------------------------------'
      END DO

      RETURN
      END 
