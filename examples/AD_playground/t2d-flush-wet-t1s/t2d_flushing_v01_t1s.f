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
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: ATL
      INTEGER, INTENT(IN) :: LTL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          :: IPOIN,ITRAC, COUNT_FLUSH, OPTION_FLUSH
      DOUBLE PRECISION :: SOMME_FLUSH, DIFFER_FLUSH
!
      INTEGER          :: P_ISUM
      DOUBLE PRECISION :: P_DSUM
      EXTERNAL         :: P_ISUM,P_DSUM
!
!***********************************************************************
! USER OUTPUT
!
      OPTION_FLUSH = 3
      IF(NTRAC.GT.0) THEN
        DO ITRAC=1,NTRAC
          ! OPTION 1: TOTAL MASS WITHIN THE BAY
          IF( OPTION_FLUSH.EQ.1 )THEN
            DIFFER_FLUSH = 0.D0
            DO IPOIN = 1,NPOIN
              IF( Y(IPOIN).GT.2898450.D0 ) THEN
                DIFFER_FLUSH = DIFFER_FLUSH + T%ADR(ITRAC)%P%R(IPOIN)
              ENDIF
            ENDDO
            IF( NCSIZE.GT.1 ) DIFFER_FLUSH = P_DSUM( DIFFER_FLUSH )
          ! OPTION 2: AVERAGE TRACER CONCENTRATION IN THE BAY
          ELSEIF( OPTION_FLUSH.EQ.2 ) THEN
            DO IPOIN = 1,NPOIN
              IF( Y(IPOIN).GT.2898450.D0 ) THEN
                SOMME_FLUSH = SOMME_FLUSH + T%ADR(ITRAC)%P%R(IPOIN)
                COUNT_FLUSH = COUNT_FLUSH + 1
              ENDIF
            ENDDO
            IF( NCSIZE.GT.1 ) THEN
              SOMME_FLUSH = P_DSUM( SOMME_FLUSH )
              COUNT_FLUSH = P_ISUM( COUNT_FLUSH )
            ENDIF
            DIFFER_FLUSH = SOMME_FLUSH / ( 1.D0*COUNT_FLUSH )
          ! OPTION 3: INFLUENCE OF FLUSHING IN THE BAY
          ELSEIF( OPTION_FLUSH.EQ.3 ) THEN
            DO IPOIN = 1,NPOIN
              IF( Y(IPOIN).GT.2898450.D0 ) THEN
                IF( T%ADR(ITRAC)%P%R(IPOIN).LT.(0.999D0) ) THEN
                  COUNT_FLUSH = COUNT_FLUSH + 1
                ENDIF
              ENDIF
            ENDDO
            IF( NCSIZE.GT.1 ) THEN
              COUNT_FLUSH = P_ISUM( COUNT_FLUSH )
            ENDIF
            DIFFER_FLUSH = 1.D0*COUNT_FLUSH
          ENDIF
        ENDDO
      ENDIF
!
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE UTIMP_TELEMAC2D


!                    *****************
                     SUBROUTINE CONDIN
!                    *****************
!
!
!***********************************************************************
! TELEMAC2D   V6P3                                   21/08/2010
!***********************************************************************
!
!brief    INITIALISES THE PHYSICAL PARAMETERS H, U, V ETC.
!
!history  J-M HERVOUET (LNHE)
!+        30/08/2007
!+        V6P0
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
!history  M.S.TURNBULL (HRW), N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        06/12/2011
!+        V6P2
!+   Addition of the Tsunami displacement (based on Okada's model)
!+   by calling CONDI_OKADA and of the TPXO tidal model by calling
!+   CONDI_TPXO (the TPXO model being coded in module TPXO)
!
!history  C.-T. PHAM (LNHE)
!+        03/09/2015
!+        V7P1
!+   Change in the number of arguments when calling CONDI_TPXO
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ITRAC,IPOIN
!
!-----------------------------------------------------------------------
!
!   INITIALISES THE TIME
!
      AT = 0.D0
!
!-----------------------------------------------------------------------
!
!   INITIALISES THE VELOCITIES: ZERO VELOCITIES
!
      CALL OS('X=0     ',X=U)
      CALL OS('X=0     ',X=V)
!
!-----------------------------------------------------------------------
!
!   INITIALISES THE WATER DEPTH H
!
      IF(CDTINI(1:10).EQ.'COTE NULLE'.OR.
     &   CDTINI(1:14).EQ.'ZERO ELEVATION') THEN
        CALL OS( 'X=0     ' , X=H )
        CALL OS( 'X=X-Y   ' , X=H , Y=ZF )
      ELSEIF(CDTINI(1:14).EQ.'COTE CONSTANTE'.OR.
     &       CDTINI(1:18).EQ.'CONSTANT ELEVATION') THEN
        CALL OS( 'X=C     ' , H , H  , H , COTINI )
        CALL OS( 'X=X-Y   ' , H , ZF , H , 0.D0   )
      ELSEIF(CDTINI(1:13).EQ.'HAUTEUR NULLE'.OR.
     &       CDTINI(1:10).EQ.'ZERO DEPTH') THEN
        CALL OS( 'X=C     ' , H , H  , H , 0.D0  )
      ELSEIF(CDTINI(1:17).EQ.'HAUTEUR CONSTANTE'.OR.
     &       CDTINI(1:14).EQ.'CONSTANT DEPTH') THEN
        CALL OS( 'X=C     ' , H , H  , H , HAUTIN )
      ELSEIF(CDTINI(1:25).EQ.'ALTIMETRIE SATELLITE TPXO'.OR.
     &       CDTINI(1:24).EQ.'TPXO SATELLITE ALTIMETRY') THEN
        CALL OS('X=-Y    ',X=H,Y=ZF)
        CALL CONDI_TPXO(NPOIN,MESH%NPTFR,MESH%NBOR%I,
     &                  X,Y,H%R,U%R,V%R,
     &                  LIHBOR%I,LIUBOR%I,KENT,KENTU,
     &                  GEOSYST,NUMZONE,LAMBD0,PHI0,
     &                  T2D_FILES,T2DBB1,T2DBB2,
     &                  MARDAT,MARTIM,INTMICON,MSL,
     &                  TIDALTYPE,BOUNDARY_COLOUR,ICALHWG)
      ELSEIF(CDTINI(1:13).EQ.'PARTICULIERES'.OR.
     &       CDTINI(1:10).EQ.'PARTICULAR'.OR.
     &       CDTINI(1:07).EQ.'SPECIAL') THEN
!
!  TO BE MODIFIED BY USER IF SPECIAL INITIAL CONDITIONS
!
        IF(LNG.EQ.1) WRITE(LU,10)
        IF(LNG.EQ.2) WRITE(LU,11)
10      FORMAT(1X,'CONDIN : AVEC DES CONDITIONS INITIALES PARTICULIERES'
     &         ,/,'         VOUS DEVEZ MODIFIER CONDIN')
11      FORMAT(1X,'CONDIN : WITH SPECIAL INITIAL CONDITIONS'
     &         ,/,'         YOU HAVE TO MODIFY CONDIN')
        CALL PLANTE(1)
        STOP
!
!  END OF CODE TO BE MODIFIED BY USER
!
      ELSE
        IF(LNG.EQ.1) THEN
        WRITE(LU,*) 'CONDIN : CONDITION INITIALE NON PREVUE : ',CDTINI
        ENDIF
        IF(LNG.EQ.2) THEN
        WRITE(LU,*) 'CONDIN: INITIAL CONDITION UNKNOWN: ',CDTINI
        ENDIF
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
!   INITIALISES TSUNAMI DISPLACEMENT
!
      IF(OPTTSUNAMI.EQ.1) THEN
        CALL CONDI_OKADA(NPOIN,X,Y,H%R,COETSUNAMI,LAMBD0,PHI0)
      ENDIF
!
!-----------------------------------------------------------------------
!
!   INITIALISES THE TRACERS
!
      IF(NTRAC.GT.0) THEN
        DO ITRAC=1,NTRAC
          CALL OS('X=C     ',X=T%ADR(ITRAC)%P,C=TRAC0(ITRAC))
!###> SEB@HRW: INITIAL CONDITIONS TO TRACK FLUSHING
          DO IPOIN = 1,NPOIN
            IF( Y(IPOIN).GT.2898450.D0 ) T%ADR(ITRAC)%P%R(IPOIN) = 1.D0
          ENDDO
!###< SEB@HRW
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
! INITIALISES THE VISCOSITY
!
      CALL OS('X=C     ',X=VISC,C=PROPNU)
!
!-----------------------------------------------------------------------
!
      RETURN
      END


#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
          INTEGER :: COMPAD_I, COMPAD_I2

          PRINT *,'You called T2D_FLUSHING_V01 ',
     $          ' AD_TELEMAC_MAIN_FINALIZE .'

        CALL DCO_T1S_GET( T%ADR(1)%P%R, PRIVE%ADR(1)%P%R, 1 )
        CALL DCO_T1S_GET( SMH%R       , PRIVE%ADR(2)%P%R, 1 )
        CALL DCO_T1S_GET( H%R         , PRIVE%ADR(3)%P%R, 1 )
!   DISP%R has different size than PRIVE       
!        CALL DCO_T1S_GET( DSIP%R      , PRIVE%ADR(4)%P%R, 1 )

          PRINT*,'# COMPAD VALUE / JACOBIAN TLM  d ZF%R/d CHESTR%R(i)'
c$$$          DO COMPAD_I=1, NPOIN
c$$$             COMPAD_I2 = COMPAD_I
c$$$             IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
c$$$             WRITE(*,'(I6,4x,7(2X,E18.10e3))' )  
c$$$     $            COMPAD_I2, X(COMPAD_I),Y(COMPAD_I), ZF%R(COMPAD_I), 
c$$$     $            PRIVE%ADR(1)%P%R(COMPAD_I),PRIVE%ADR(2)%P%R(COMPAD_I),
c$$$     $            PRIVE%ADR(3)%P%R(COMPAD_I),PRIVE%ADR(4)%P%R(COMPAD_I)
c$$$          ENDDO
          PRINT *,'# SENSNORM 1 :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
          PRINT *,'# SENSNORM 2 :: ',SQRT(SUM(PRIVE%ADR(2)%P%R**2))
          PRINT *,'# SENSNORM 3 :: ',SQRT(SUM(PRIVE%ADR(3)%P%R**2))
          PRINT *,'# SENSNORM 4 :: ',SQRT(SUM(PRIVE%ADR(4)%P%R**2))
          PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'
      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE



      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE

!      PRINT *,'You called T2D_FLUSHING_V01 AD_TELEMAC2D_INITIALIZE_END.'
        ! number of siphen (first dime of *sip) NSIPH
!!$        CALL DCO_T1S_SET( ALTSIP%R(1,1), 1.D0, 1 )
!!$        CALL DCO_T1S_SET( ALTSIP%R(1,2), 1.D0, 1 )
!!$        CALL DCO_T1S_SET( SECSIP%R(1), 1.D0, 1 )
!        ALTSIP%R = 3.D0 * ALTSIP%R
!        SECSIP%R = 3.D0 * SECSIP%R

        CALL DCO_T1S_SET( ALTSIP%R, 1.D0, 1 )
        CALL DCO_T1S_SET( SECSIP%R, 1.D0, 1 )

        !!  reset tangent output space
        PRIVE%ADR(1)%P%R = 0.D0
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END



      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        DOUBLE PRECISION :: tmp

        PRINT *,'You called T2D_FLUSHING_V01  ',
     $          'AD_TELEMAC2D_TIMESTEP_END .'

        CALL DCO_T1S_GET( T%ADR(1)%P%R(2015), tmp, 1 )
        PRINT *,' T(2015) T1S  :: ', tmp

!       TRACER 
        CALL DCO_T1S_GET( T%ADR(1)%P%R, PRIVE%ADR(1)%P%R, 1 )
!       WATER EXCHANGE
        CALL DCO_T1S_GET( SMH%R       , PRIVE%ADR(2)%P%R, 1 )
        CALL DCO_T1S_GET( H%R         , PRIVE%ADR(3)%P%R, 1 )
!
!   DISP%R has different size than PRIVE       
!       CALL DCO_T1S_GET( DSIP%R, PRIVE%ADR(4)%P%R, 1 )

!        PRINT *,'||T||     :: ',SQRT(SUM(T%ADR(1)%P%R**2))
!        PRINT *,'DISP      :: ',DSIP%R
        PRINT *,'SENSNORM 1 :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
        PRINT *,'SENSNORM 2 :: ',SQRT(SUM(PRIVE%ADR(2)%P%R**2))
        PRINT *,'SENSNORM 3 :: ',SQRT(SUM(PRIVE%ADR(3)%P%R**2))
        PRINT *,'SENSNORM 4 :: ',SQRT(SUM(PRIVE%ADR(4)%P%R**2))

      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END

#endif !  COMPAD

