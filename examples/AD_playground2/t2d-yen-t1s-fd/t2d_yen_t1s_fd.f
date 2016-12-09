#ifdef COMPAD_DCO_T1S
      SUBROUTINE AD_TELEMAC2D_MAIN_INIT
        USE DECLARATIONS_SISYPHE
        IMPLICIT NONE
        INTEGER                         :: I
        !! PRINT ALWAYS                         (LOGICAL)
        FD_CHECK_SHOW_ALWAYS  = .FALSE.
        !! SHOW ARGUMENTS TOO                   (LOGICAL)
        FD_CHECK_SHOW_ARGS    = .FALSE.
      END SUBROUTINE AD_TELEMAC2D_MAIN_INIT


      SUBROUTINE AD_SISYPHE_INITIALISATION_END
        USE DECLARATIONS_SISYPHE
        IMPLICIT NONE
        INTEGER                         :: I
!! INITIALISE OUTPUT TANGETS TO ZERO 
        DO I = 1, NADVAR
           ADVAR%ADR(i)%P%R = 0.D0
        END DO
!! DO THE SEEDING OF TANGENTS
! seed the mean grain size
        CALL DCO_T1S_SET( FDM(1),         1.D0, 1 )
!
!
!
!
!  CHECK TANGENTS AGAINST FINITE DIFFERENCES
!
        !! EPSILON for FINITE DIFFERENCES       (DOUBLE PRECISION)       
        FD_CHECK_EPS          = 1e-8

        !! PRINT ALWAYS                         (LOGICAL)
        FD_CHECK_SHOW_ALWAYS  = .FALSE.

        !! SHOW ARGUMENTS TOO                   (LOGICAL)
        FD_CHECK_SHOW_ARGS    = .FALSE.


        !! NUMBER OF DIGITS THAT MUST MATCH IN FS AND T1S
        !!   FD_CHECK_MINDIGITS      (INTEGER)   
        !!   DEFAULT :: FD_CHECK_MINDIGITS    = 7
        PRINT *,'   FD_CHECK_MINDIGITS :: ', FD_CHECK_GET_MINDIGITS()
        CALL FD_CHECK_SET_MINDIGITS( 4 )
        PRINT *,'   FD_CHECK_MINDIGITS :: ', FD_CHECK_GET_MINDIGITS()

        !! DONT TEST TANGENTS WITH ABSOLUTE  VALUE LESS THAN
        !!    FD_CHECK_ABS_IGNORE   (DOUBLE PRECISION)
        !!    DEFAULT ::   FD_CHECK_ABS_IGNORE   = 1e-4
        PRINT *,'   FD_CHECK_ABS_IGNORE :: ', FD_CHECK_GET_ABS_IGNORE()
        CALL FD_CHECK_SET_ABS_IGNORE( 1.D-3 )
        PRINT *,'   FD_CHECK_ABS_IGNORE :: ', FD_CHECK_GET_ABS_IGNORE()

!
!
!  RANGE CHECK for TANGENTS und VALUES
!
! DCO_T1S_CHECK_DERIV_SETUP  DCO_T1S_CHECK_VALUE_SETUP
! 1: test ein / ausschalten
! 2,3: Grenzen
! 4: Teste Betrag des Wertes 
! 5: immer was ausgeben (.true.) nur ausgabe, wenn was schief geht (.false.)
! 6: warte auf INTEGER input 
! 7: IOC  iochannel für ausgabe
! 8: check_tellwhat
!          CALL DCO_T1S_CHECK_DERIV_SETUP( .TRUE.  , -1.01D0, 1.01D0,
!     $         .TRUE. , .TRUE., .FALSE.  ) !, 6, .FALSE. )

!          CALL DCO_T1S_CHECK_VALUE_SETUP( .TRUE.  , -1.01D0, 1.01D0,
!     $         .TRUE. , .FALSE., .FALSE. ) !, 6, .FALSE. )

! CHECK for non finite IEEE values (INF,NAN, etc )
! DCO_T1S_CHECK_IEEE_SETUP
! 1: test ein / ausschalten
!  SUBROUTINE DCO_T1S_CHECK_IEEE_SETUP( nonfinite,   &
!       &     printall, wait, ioc, tell )
! 2: immer was ausgeben (.true.) nur ausgabe, wenn was schief geht (.false.)
! 3: warte auf INTEGER input 
! 4: IOC  iochannel für ausgabe
! 5: check_tellwhat
!          CALL DCO_T1S_CHECK_IEEE_SETUP( .TRUE., .TRUE., .TRUE. ) 
!
!! set breakpoint in gdb to find violations:
!!!!
!!  catch all violations  (DERIV,VALUE,IEEE)
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break
!!!! jump to operation that causes violation 
!!!!   up 6
!!!!
!!  catch specific violations
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_deriv
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_value
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_ieee
!!!! jump to operation that causes violation 
!!!!   up 5
      END SUBROUTINE AD_SISYPHE_INITIALISATION_END

      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
! roughness coefficient
!            CALL DCO_T1S_SET( CHESTR%R, 1.D-3, 1 )
!
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END

      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        USE DECLARATIONS_SISYPHE, ONLY : E
        IMPLICIT NONE
        INTEGER, SAVE                   :: CNT = 0
        INTEGER                         :: I

        CALL DCO_T1S_GET( E%R, ADVAR%ADR(1)%P%R, 1 )
        CALL DCO_T1S_GET( H%R, ADVAR%ADR(2)%P%R, 1 )
        CALL DCO_T1S_GET( U%R, ADVAR%ADR(3)%P%R, 1 )
        CALL DCO_T1S_GET( V%R, ADVAR%ADR(4)%P%R, 1 )
!
        CNT = CNT+1
        DO I = 1, NADVAR
           WRITE(LU,*) '# AD NORM ||',TRIM(NAMES_ADVAR(i)),'||  (',
     $          CNT,')  :: ',  SQRT(SUM(ADVAR%ADR(i)%P%R**2))

      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
#endif !  COMPAD_DCOT1S

!                       *****************
                        SUBROUTINE CORFON
!                       *****************
!
!***********************************************************************
! TELEMAC 2D VERSION 5.2          01/03/90    J-M HERVOUET
!***********************************************************************
!
!  USER SUBROUTINE CORFON
!
!  FUNCTION  : MODIFICATION OF THE BOTTOM TOPOGRAPHY
!
!
!-----------------------------------------------------------------------
!  ARGUMENTS USED IN THE EXAMPLE
! .________________.____.______________________________________________
! |      NOM       |MODE|                   ROLE
! |________________|____|_______________________________________________
! |      ZF        |<-->| FOND A MODIFIER.
! |      X,Y,(Z)   | -->| COORDONNEES DU MAILLAGE (Z N'EST PAS EMPLOYE).
! |      A         |<-- | MATRICE
! |      T1,2      | -->| TABLEAUX DE TRAVAIL (DIMENSION NPOIN)
! |      W1        | -->| TABLEAU DE TRAVAIL (DIMENSION 3 * NELEM)
! |      NPOIN     | -->| NOMBRE DE POINTS DU MAILLAGE.
! |      PRIVE     | -->| TABLEAU PRIVE POUR L'UTILISATEUR.
! |      LISFON    | -->| NOMBRE DE LISSAGES DU FOND.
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
      INTEGER I
      DOUBLE PRECISION L, MPZ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL MAS
!
!-----------------------------------------------------------------------
!
!  LISSAGES EVENTUELS DU FOND
!
      IF(LISFON.GT.0) THEN
!
        MAS=.TRUE.
        CALL FILTER(ZF,MAS,T1,T2,AM1,'MATMAS          ',
     &              1.D0,T1,T1,T1,T1,T1,T1,MESH,MSK,MASKEL,LISFON)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      MPZ = 9.964433629385642D0
!
      DO I=1,NPOIN
!
! part1: straight flume left
! at the end (11.5 m, z = 9.977)
        IF (X(I).LE. 101.1819D0.AND.y(i).LE.42.6371D0) THEN
          ZF%R(I) = 10.D0 - ABS(Y(I)-31.1371D0)*0.002D0
        ENDIF
!    
! part II: bend 
!
! midpoint is at x 101.1819 and 104.6819 + 4.0
! the length of the circle part is l_circle_part = (pi*4.0)/2.0
! l_circle_part = 6.283185307179586 (1/4 of the circle)
! z at the start of the circle part = 9.977
! z at the middle of the circle part = 9.964433629385642
! z at the end of the circle part = 9.951867258771284
! radius is 4.0
!
        IF (Y(I).GT.42.6371D0) THEN
           L=3.141592654D0*4.0D0*                                                                                        
     &     (1.5707963D0-DACOS((ABS(X(I)-101.1819D0))/                                                                     
     &     (SQRT((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2))))/                                                            
     &     3.141592654D0 
!
          IF(X(I).LT.101.1819D0) THEN
              ZF%R(I) = L*(0.002D0) + MPZ
          ENDIF
!
          IF(X(I).GE.101.1819D0) THEN
            ZF%R(I) = L*(-0.002D0) + MPZ 
          ENDIF
        ENDIF
!
! part III: straight part right
! starts with ~ 9.961192852465999
        IF (x(I).GE.101.1819D0.AND.Y(I).LE.42.6371D0) THEN
          ZF%R(I)= 9.951867258771284D0-(42.6371D0-Y(I))*(0.002D0) 
        ENDIF 
!    
      END DO


! Change of  Bottom slope
!      DO I=1,NPOIN
!        IF (X(I).LE.101.1819D0.AND.Y(I).LE.42.6371) THEN
!
!        ENDIF
!        IF (Y(I).GT.42.6371D0) THEN
!!         IF (((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2).GE.12.0409D0
!!     *  .AND.((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2)
!!     *  .LE.20.5209D0) THEN
! Calculating the length of a circle section
!          IF (X(I).LT.101.1819D0) THEN
!!          R=SQRT((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2)
!            L=3.141592654D0*4.0D0*
!     &     (1.5707963D0-DACOS((ABS(X(I)-101.1819D0))/
!     &     (SQRT((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2))))/
!     &     3.141592654D0
!            ZF%R(I) = L*(0.0016D0) + 9.97072D0
!          ENDIF
!          IF (X(I).GT.101.1819D0) THEN
!!          R=SQRT((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2)
!            L=3.141592654D0*4.D0*
!     &     (1.5707963D0-DACOS((ABS(X(I)-101.1819D0))/
!     &     (SQRT((X(I)-101.1819D0)**2+(Y(I)-42.6371D0)**2))))/
!     &     3.141592654D0
!            ZF%R(I) = L*(-0.0016D0) + 9.97072D0
!          ENDIF
!!         ENDIF
!        ENDIF
!        IF (X(I).GE.101.1819D0.AND.Y(I).LE.42.6371D0) THEN
!          ZF%R(I) = (ABS(Y(I)-42.6371D0))*(-0.0016D0) + 9.95954D0
!        ENDIF
!        IF (X(I).LE.101.1819D0.AND.Y(I).LE.42.8D0.AND.Y(I).GE.42.5D0)
!     &  THEN
!          ZF%R(I) = 9.98145D0
!        ENDIF
!        IF (X(I).GE.101.1819D0.AND.Y(I).LE.42.6D0.AND.Y(I).GE.42.45D0)
!     &  THEN
!          ZF%R(I) = 9.960055D0
!        ENDIF
!      END DO
!
      IF(LNG.EQ.1) THEN
        IF(LISFON.EQ.0) THEN
          WRITE(LU,*)
          WRITE(LU,*) 'CORFON (TELEMAC2D) : PAS DE MODIFICATION DU FOND'
          WRITE(LU,*)
        ELSE
          WRITE(LU,*)
          WRITE(LU,*) 'CORFON (TELEMAC2D) : ',LISFON,' LISSAGES DU FOND'
          WRITE(LU,*)
        ENDIF
      ENDIF
      IF(LNG.EQ.2) THEN
        IF(LISFON.EQ.0) THEN
          WRITE(LU,*)
          WRITE(LU,*) 'CORFON (TELEMAC2D): NO MODIFICATION OF BOTTOM'
          WRITE(LU,*)
        ELSE
          WRITE(LU,*)
          WRITE(LU,*) 'CORFON (TELEMAC2D): ',LISFON,' BOTTOM SMOOTHINGS'
          WRITE(LU,*)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
