!                    ***************
                     SUBROUTINE QPOROS

     &( TSTOT , TSDER , F , CG,  LT, 
     &  NF    , NPLAN  , NPOIN2   , AMORP )

!***********************************************************************
! TOMAWAC   V7P3
!***********************************************************************
!
!brief    Takes into account the friction due to porous media 
!
!history  THIERRY FOUQUET (EDF - LNHE)
!+        27/03/2018
!+        V7P3
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BETA           |<--| WORK TABLE OU ALPHA (NPOIN2)
!| F              |-->| DIRECTIONAL SPECTRUM
!| CG             |<--| DISCRETIZED GROUP VELOCITY
!| NF             |-->| NUMBER OF FREQUENCIES
!| NPLAN          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| TSDER          |<->| DERIVED PART OF THE SOURCE TERM CONTRIBUTION
!| TSTOT          |<->| TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!

      USE DECLARATIONS_TOMAWAC, ONLY: DEUPI, GRAVIT, FREQ, DEPTH, X, Y
!
      USE INTERFACE_TOMAWAC, EX_POROS => QPOROS
      IMPLICIT NONE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      INTEGER, INTENT(IN)             :: NF,NPLAN,NPOIN2,LT
      DOUBLE PRECISION, INTENT(INOUT) :: AMORP(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TSTOT(NPOIN2,NPLAN,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TSDER(NPOIN2,NPLAN,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: CG(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(IN)    :: F(NPOIN2,NPLAN,NF)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      
      INTEGER N
! THe complexe dispersive function and its derivative.       
      COMPLEX FONC, DERFONC, SECONDFONC, DERTROIS
      EXTERNAL FONC, DERFONC, SECONDFONC, DERTROIS
! ALPHA MIGHT BE READ IN A FILE OR SET BY POLYNOME      
      DOUBLE PRECISION GAMMA, ALPHA, INIT, AMOR
      COMPLEX X0,X1,X2,X3, PHI, PHI1
      COMPLEX LPRIM,INVLPRIM,LSECOND,LTIERCE
      COMPLEX TEMP
      COMPLEX FPRIM,FSECOND
      DOUBLE PRECISION TAU,COEFF,CA,S
      INTEGER IP,JF,JP
      IF (LT.EQ.1) THEN 
!     TAUX DE POROSITE 
        TAU=0.8
!     COEFFICIENT DE MASSE AJOUTEE      
        CA=2.5
!     COEFFICIENT D'AMORTISSEMENT 
        COEFF=1
!     AUTRE COEFF POROSITE 
        S=1+CA*(1-TAU)/TAU
        TEMP=CMPLX(S,1)
!     COEFFICIENT DE POROSITE
        PHI=TAU*TEMP/(S**2+COEFF**2)
        ALPHA=0.8
        phi1=cmplx(1,0)
        DO IP=1,NPOIN2
          IF(X(IP).GE.40.AND.X(IP).LE.50.AND.Y(IP).GE.4.AND.Y(IP).LE.5)
     &          THEN
            ALPHA=0.8
            DO JF=1,NF
              GAMMA=(DEUPI*FREQ(JF))**2*DEPTH(IP)/GRAVIT
              INIT=1
              DO N=1,10
                 INIT=GAMMA/TANH(INIT)
              ENDDO
              X0=CMPLX(INIT,0)
!      CALCULATION OF COMPLEXE WAVE NUMBER ACCORDING TO Liou 2006 
              LPRIM=DERFONC(X0,GAMMA,PHI1,ALPHA)
              INVLPRIM=1./LPRIM
              FPRIM=DERFONC(X0,GAMMA,PHI,ALPHA)
              FSECOND=SECONDFONC(X0,GAMMA,PHI,ALPHA)
              LSECOND=SECONDFONC(X0,GAMMA,PHI1,ALPHA)
              LTIERCE=DERTROIS(X0, GAMMA, PHI1,ALPHA)
              X1=-FONC(X0,GAMMA,PHI,ALPHA)*INVLPRIM
              X2=-INVLPRIM*(0.5*LSECOND*X1**2+(FPRIM-LPRIM)*X1)
              X3=-INVLPRIM*(LSECOND*X1*X2+(FPRIM-LPRIM)*X2
     &             +0.5*(FSECOND-LSECOND)*X1**2+1./6.*X1**3*LTIERCE)
              
              AMORP(IP,JF)=2*CG(IP,JF)*AIMAG(X0+X1+X2+X3)
            ENDDO
          ELSE
            DO JF=1,NF
              AMORP(IP,JF)=0.
            ENDDO  
          ENDIF
        ENDDO
      ENDIF                     !LT.LT.1
      DO IP=1,NPOIN2
        DO JF=1,NF
          DO JP=1,NPLAN
            TSTOT(IP,JP,JF) = TSTOT(IP,JP,JF)+AMORP(IP,JF)*F(IP,JP,JF)
            TSDER(IP,JP,JF) = TSDER(IP,JP,JF)+AMORP(IP,JF)
          ENDDO
        ENDDO  
      ENDDO
      END 

!-----------------------------------------------------------------------      
      FUNCTION FONC(X, GAMMA, PHI, ALPHA)
!
      IMPLICIT NONE
      COMPLEX FONC
      DOUBLE PRECISION, INTENT(IN) :: GAMMA, ALPHA
      COMPLEX, INTENT(IN) :: X, PHI
      INTRINSIC TANH

      DOUBLE PRECISION BETA
      BETA=1-ALPHA
      FONC=GAMMA-X*TANH(BETA*X)-PHI*TANH(ALPHA*X)*(X-GAMMA*TANH(BETA*X))
      RETURN
      END
!-----------------------------------------------------------------------      
      FUNCTION DERFONC(X, GAMMA, PHI, ALPHA)
!
      IMPLICIT NONE
      COMPLEX DERFONC
      DOUBLE PRECISION, INTENT(IN) :: GAMMA, ALPHA
      COMPLEX, INTENT(IN) :: X, PHI
      INTRINSIC TANH,COSH

      DOUBLE PRECISION BETA
      BETA=1-ALPHA
      DERFONC=-PHI*TANH(ALPHA*X)*(1-GAMMA*BETA/(COSH(BETA*X)**2))
     &        -PHI*ALPHA*(X-GAMMA*TANH(BETA*X))/COSH(ALPHA*X)**2
     &     -BETA*X/COSH(BETA*X)**2-TANH(BETA*X)
      RETURN
      END
!-----------------------------------------------------------------------      
      FUNCTION SECONDFONC(X, GAMMA, PHI,  ALPHA)
!
      IMPLICIT NONE
      COMPLEX SECONDFONC
      DOUBLE PRECISION, INTENT(IN) :: GAMMA, ALPHA
      COMPLEX, INTENT(IN) :: X, PHI
      INTRINSIC TANH,COSH

      DOUBLE PRECISION BETA
      BETA=1-ALPHA

      SECONDFONC=
     & -2*PHI*ALPHA*(1-BETA*GAMMA/COSH(BETA*X)**2)
     &                          /COSH(ALPHA*X)**2
     &           -2*PHI*GAMMA*BETA**2*TANH(ALPHA*X)*TANH(BETA*X)
     &                          /COSH(BETA*X)**2
     &     +2 * ALPHA**2 *PHI*(X-GAMMA*TANH(BETA*X))*TANH(ALPHA*X)
     &     /COSH(ALPHA*X)**2
     &           +(2*X*BETA**2*TANH(BETA*X)-2*BETA)/COSH(BETA*X)**2
      
      RETURN
      END
!-----------------------------------------------------------------------      
      FUNCTION DERTROIS(X, GAMMA, PHI,  ALPHA)
!
      IMPLICIT NONE
      COMPLEX DERTROIS
      DOUBLE PRECISION, INTENT(IN) :: GAMMA, ALPHA
      COMPLEX, INTENT(IN) :: X, PHI
      INTRINSIC TANH,COSH

      DOUBLE PRECISION BETA
      BETA=1.D0-ALPHA

      DERTROIS=
     & -4.D0*PHI*ALPHA*BETA*GAMMA*(BETA*TANH(BETA*X)
     &                              +ALPHA*TANH(ALPHA*X))
     &                          /(COSH(ALPHA*X)**2*COSH(BETA*X)**2)
     &           +4.D0*PHI*ALPHA**2*TANH(ALPHA*X)/(COSH(ALPHA*X)**2)
     &           -2.D0*PHI*GAMMA*BETA**2/(COSH(BETA*X)**2)*
     &              ( ALPHA*TANH(BETA*X)/(COSH(ALPHA*X)**2)
     &                +BETA*TANH(ALPHA*X)/(COSH(BETA*X)**2)
     &                -2.D0*BETA*TANH(ALPHA*X)*TANH(BETA*X)**2 )   
     &           +2.D0*PHI*ALPHA**2/(COSH(ALPHA*X)**2)*
     &              ( (1.D0-GAMMA*BETA/(COSH(BETA*X)**2))*TANH(ALPHA*X)
     &                +(X-GAMMA*TANH(BETA*X))*
     &                 (ALPHA/(COSH(ALPHA*X)**2)
     &                  -2*ALPHA*TANH(ALPHA*X)**2) )
     &            +(2.D0*X*BETA**3/(COSH(BETA*X)**2)
     &               +6.D0*BETA**2*TANH(BETA*X)
     &               -4*X*BETA**3*TANH(BETA*X)**2
     &              )/(COSH(BETA*X)**2)
      RETURN
      END
