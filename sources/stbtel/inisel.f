!                       *****************
                        SUBROUTINE INISEL
!                       *****************
!
     &(NPOIN1,TYPELE,STD,NSFOND,FUSION,IHAUT,NGEO,NFO1)
!
!***********************************************************************
! PROGICIEL : STBTEL  V5.2           11/02/93    J.M. JANIN
!***********************************************************************
!
!   FONCTION  : RECHERCHE LES NOMBRES TOTAUX DE NOEUDS ET D'ELEMENTS DU
!               MAILLAGE DANS LE FICHIER D'ENTREE SELAFIN
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .________________.____.______________________________________________
! |      NOM       |MODE|                   ROLE
! |________________|____|______________________________________________
! | NPOIN1         |<-- | NOMBRE REEL DE POINTS DU MAILLAGE
! |                |    | (NPOIN REPRESENTE L'INDICE MAX DES NOEUDS CAR
! |                |    | SUPERTAB LAISSE DES TROUS DANS LA NUMEROTATION
! | TYPELE         |<-- | TYPE D'ELEMENTS
! | IHAUT          |<-- | NUMERO DE LA VARIABLE HAUTEUR D'EAU
! |________________|____|______________________________________________
! | COMMON:        |    |
! |  GEO:          |    |
! |    MESH        |<-- | TYPE DES ELEMENTS DU MAILLAGE
! |    NDP         | -->| NOMBRE DE NOEUDS PAR ELEMENTS
! |    NPOIN       |<-- | NOMBRE TOTAL DE NOEUDS DU MAILLAGE
! |    NELEM       |<-- | NOMBRE TOTAL D'ELEMENTS DU MAILLAGE
! |    NPMAX       | -->| DIMENSION EFFECTIVE DES TABLEAUX X ET Y
! |                |    | (NPMAX = NPOIN + 0.1*NELEM)
! |    NELMAX      | -->| DIMENSION EFFECTIVE DES TABLEAUX CONCERNANT
! |                |    | LES ELEMENTS (NELMAX = NELEM + 0.2*NELEM)
! |  FICH:         |    |
! |    NRES        |--> | NUMERO DU CANAL DU FICHIER DE SERAFIN
! |    NGEO        |--> | NUMERO DU CANAL DU FICHIER MAILLEUR
! |    NLIM        |--> | NUMERO DU CANAL DU FICHIER DYNAM DE TELEMAC
! |    NFO1        |--> | NUMERO DU CANAL DU FICHIER TRIANGLE TRIGRID
! |________________|____|______________________________________________
! MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)
!-----------------------------------------------------------------------
! APPELE PAR : HOMERE
! APPEL DE : -
!***********************************************************************
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN,
     &                MAILLE,TYP_ELEM,TYP_BND_ELEM,nptir,fformat
      USE INTERFACE_STBTEL, EX_INISEL => INISEL
      USE INTERFACE_HERMES
      IMPLICIT NONE
!
      INTEGER, INTENT(INOUT) :: NPOIN1,NSFOND
      CHARACTER(LEN=11), INTENT(INOUT) :: TYPELE
      CHARACTER(LEN=3), INTENT(IN) :: STD
      LOGICAL, INTENT(IN) :: FUSION
      INTEGER, INTENT(INOUT) :: IHAUT
      INTEGER, INTENT(IN) :: NGEO , NFO1
!
      INTEGER NVAR , I , IB(10)
!
!
! COMMON
!
      character(len=16), allocatable :: varunit(:), varname(:)
      integer :: ierr
!
!
!=======================================================================
! LECTURE SEQUENTIELLE DU FICHIER ET RECHERCHE ENREGISTREMENT 5
!=======================================================================
!
      CALL GET_DATA_NVAR(FFORMAT, NGEO, NVAR, IERR)
      CALL CHECK_CALL(IERR, 'INISEL:GET_DATA_NVAR')

      allocate(varunit(nvar))
      allocate(varname(nvar))
      CALL get_data_var_list(fformat,ngeo,nvar,varname,varunit,ierr)
      call check_call(ierr, 'inisel:get_data_var_list')

      DO I=1,NVAR
        IF( varname(i) .EQ. 'FOND            ' .OR.
     &      varname(i) .EQ. 'BOTTOM          ' ) NSFOND = I
        IF( varname(i) .EQ. 'HAUTEUR D''EAU   ' .OR.
     &      varname(i) .EQ. 'WATER DEPTH     ' ) IHAUT = I
      ENDDO

      deallocate(varunit)
      deallocate(varname)
!
!=======================================================================
! AFFECTATION DES VALEURS LUES AUX VARIABLES CONCERNEES
!=======================================================================
!
      ! TEST FOR TRIANGLE
      TYP_elem = TRIANGLE_ELT_TYPE
      CALL GET_MESH_NELEM(FFORMAT,NGEO,TYP_elem,NELEM,IERR)
      CALL CHECK_CALL(IERR,'inisel:GET_MESH_NELEM:TRIANGLE')
      NDP = 3
      IF(NELEM.EQ.0) THEN
        ! TEST FOR QUADRANGLE
        TYP_elem = QUADRANGLE_ELT_TYPE
        CALL GET_MESH_NELEM(FFORMAT,NGEO,TYP_elem,NELEM,IERR)
        CALL CHECK_CALL(IERR, 'inisel:GET_MESH_NELEM:QUADRANGLE')
        NDP = 4
        IF(NELEM.EQ.0) THEN
          WRITE(LU,*) 'NO 2D ELEMENTS IN A 2D MESH'
          CALL PLANTE(1)
        ENDIF
      ENDIF
      typ_bnd_elem = POINT_BND_ELT_TYPE

      call get_mesh_npoin(fformat,ngeo,typ_elem,npoin,ierr)
      call check_call(ierr, 'get_mesh_npoin:tria')

      call get_mesh_nptir(fformat,ngeo,nptir,ierr)

      NPOIN1= NPOIN
!
!=======================================================================
! LECTURE SEQUENTIELLE DU SECOND FICHIER EN CAS DE FUSION
!=======================================================================
!
      IF (FUSION) THEN
!
        CALL GET_MESH_NELEM(FFORMAT,NFO1,TYP_elem,ib(1),IERR)
        CALL CHECK_CALL(IERR,'inisel:GET_MESH_NELEM:TRIANGLE')

        call get_mesh_npoin(fformat,nFO1,typ_elem,ib(2),ierr)
        call check_call(ierr, 'get_mesh_npoin:tria')

        call get_mesh_npoin_per_element(fformat,nfo1,typ_elem,
     &                                  ib(3),ierr)
!
        NELEM = NELEM + IB(1)
        NPOIN = NPOIN + IB(2)
!
        IF (NDP.NE.IB(3)) THEN
          WRITE(LU,3130)
 3130     FORMAT(' INISEL : TYPES OF MESH INHOMOGENEOUS')
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ENDIF
!
!=======================================================================
! MISE DES VALEURS DE MESH AU STANDARD TELEMAC
!=======================================================================
!
      IF (NDP.EQ.4) THEN
        MESH = 2
        TYPELE = 'QUADRANGLES'
      ELSEIF (NDP.EQ.3) THEN
        MESH = 3
        TYPELE = 'TRIANGLES  '
      ELSE
        WRITE(LU,3140) MESH
 3140   FORMAT(' INISEL : TYPE OF MESH NOT AVAILABLE IN TELEMAC,
     &           MESH = ',I4)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      RETURN
      END
