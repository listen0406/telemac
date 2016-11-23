      SUBROUTINE AD_TELEMAC2D_END
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      IMPLICIT NONE
      INTEGER :: I, J

!!!
!!!   JR: loop over all timesteps, who has to be written is selected 
!!!       by bief_desimp via LEOPRD
!!!
      DO i=0, NIT
!!!
!!!      JR: setting AT and LT correctly seems to be neccessary
!!!
         AT = i*DT
         LT = i
!     | LEOPRD         |-->| GRAPHIC PRINTOUT PERIOD
!     | LISPRD         |-->| LISTING PRINTOUT PERIOD
         WRITE(*,*) '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!'
         WRITE(*,*) ' I ' ,i, ' AT: ', AT
         WRITE(*,*) '   LISPRD ', LISPRD,'   LEOPRD ', LEOPRD
         WRITE(*,*) ' BIEF_DESIMP CALL ARGS:'
         WRITE(*,*) T2D_FILES(T2DRES)%FMT, NPOIN, T2D_FILES(T2DRES)%LU
         WRITE(*,*) AT,LT, LISPRD,LEOPRD
         WRITE(*,*) PTINIG,PTINIL
         WRITE(*,*) '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!'

         
!!!
!!!      JR: dummy data modification
!!!
         PRIVE%ADR(1)%P%R = (/ (REAL(J*LT)*NPOIN/REAL(NPOIN),J=1,NPOIN)/)
         PRIVE%ADR(4)%P%R = 1000*LT
         
!!!
!!!      JR: write to file finally
!!!          Note: what to write seems to be selected by magic
!!!                from VASOR ....
!!!                Maybe we overwrite all data of time step, in
!!!                that case we might modify SORLEO
!!!
         CALL BIEF_DESIMP(T2D_FILES(T2DRES)%FMT, VARSOR,
     &        NPOIN,T2D_FILES(T2DRES)%LU,'STD',
     &        AT, LT,     
     &        LISPRD,LEOPRD,
     &        SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL ) !,
!     &     IIMP=IMP,ILEO=LEO,COMPGRAPH=COMPLEO)
      END DO

      RETURN
      END 
