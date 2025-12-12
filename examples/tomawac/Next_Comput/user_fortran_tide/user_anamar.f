!> @brief USER SPECIFIES AN ANALYTICAL TIDE :
!!        WATER LEVEL AND CURRENT SPEED ARE VARIABLE IN TIME.
!!
!! @param[in]     AT     COMPUTATION TIME
!! @param[in]     DDC    DATE OF COMPUTATION BEGINNING
!! @param[out]    DZHDT  VARIATION TEMPORELLE DE LA HAUTEUR DE MAREE
!! @param[out]    LT     NUMBER OF THE TIME STEP CURRENTLY SOLVED
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     UC     CURRENT VELOCITY ALONG X AT THE MESH POINTS
!! @param[in]     VC     CURRENT VELOCITY ALONG Y AT THE MESH POINTS
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[out]    ZM     DEPTH AT TIME AT, AT THE MESH POINTS
!! @param[in]     ZM1    DEPTH AT TIME TM1, AT THE MESH POINTS
!! @param[in]     ZM2    DEPTH AT TIME TM2, AT THE MESH POINTS
      SUBROUTINE USER_ANAMAR
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_USER_ANAMAR => USER_ANAMAR
      USE DECLARATIONS_TOMAWAC, ONLY : UC, VC, DEPTH, DZHDT, NPOIN2,  AT
      IMPLICIT NONE
      DOUBLE PRECISION UCONST,VCONST,HCONST
      INTEGER IP
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!     COMMENT THE 5 LINES

!      WRITE(LU,*) 'CALL TO USER_ANAMAR'
!      WRITE(LU,*) 'IF YOU WANT AN ANALYTICAL TIDAL MODIFY ANAMAR'
!      WRITE(LU,*) 'OR MAY BE IT MEANS YOU DID NOT SPECIFY YOUR FILE'
!      WRITE(LU,*)'BINARY TIDAL WATER LEVEL FILE OR BINARY CURRENTS FILE'
!      CALL PLANTE(1)
!-----------------------------------------------------------------------
!     EXAMPLE 1
!-----------------------------------------------------------------------
!
      UCONST=5.D0
      VCONST=4.D0
      HCONST=0.5D0
!
      DO IP=1,NPOIN2
        UC(IP)   = UCONST*AT/350.D0
        VC(IP)   = VCONST*AT/350.D0
        DEPTH(IP)= HCONST*(350.D0+AT)/350.D0
        DZHDT(IP)= HCONST/350.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
