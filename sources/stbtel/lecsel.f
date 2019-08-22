!                       *****************
                        SUBROUTINE LECSEL
!                       *****************
!
     &(XINIT,YINIT,IKINIT,NPINIT,NEINIT,X,Y,IKLE,IKLES,W,TITRE,TEXTE,
     & NVARIN,NVAR2,STD,FUSION,NGEO,NFO1,IPOBO,IPARAM,DATE,
     & TIME)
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
! |    NGEO       |--> | NUMERO DU CANAL DU FICHIER MAILLEUR
! |    NLIM      |--> | NUMERO DU CANAL DU FICHIER DYNAM DE TELEMAC
! |    NFO1      |--> | NUMERO DU CANAL DU FICHIER TRIANGLE TRIGRID
! |________________|____|______________________________________________
! MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)
!-----------------------------------------------------------------------
! APPELE PAR : HOMERE
! APPEL DE : -
!***********************************************************************
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,NDP,NPOIN,NELMAX,fformat,
     &                               typ_elem,typ_bnd_elem
      USE INTERFACE_HERMES
      USE INTERFACE_STBTEL, EX_LECSEL => LECSEL
      IMPLICIT NONE
!
      DOUBLE PRECISION, INTENT(INOUT) :: XINIT(*), YINIT(*), X(*), Y(*)
      REAL, INTENT(INOUT) :: W(*)
      INTEGER, INTENT(IN) :: NGEO , NFO1
      INTEGER, INTENT(INOUT) :: IPARAM(10),DATE(3),TIME(3)
      INTEGER, INTENT(INOUT) :: NEINIT , NPINIT
      INTEGER, INTENT(INOUT) :: NVARIN , NVAR2
      INTEGER, INTENT(INOUT) :: IKINIT(NELEM,NDP)
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,NDP),IKLES(NDP,NELEM)
      INTEGER, INTENT(INOUT) :: IPOBO(*)
      LOGICAL, INTENT(IN) :: FUSION
      CHARACTER(LEN=72), INTENT(INOUT) :: TITRE
      CHARACTER(LEN=32), INTENT(INOUT) :: TEXTE(26)
      CHARACTER(LEN=3), INTENT(IN) ::  STD
!
      INTEGER NPOIN1 , NELEM1 , NPOIN2 , NELEM2
      INTEGER I , IELEM
      CHARACTER(LEN=80) full_title

      character(len=16), allocatable :: varunit(:), varname(:)
      integer :: ierr
      integer datetime(6)
      integer nptfr
!
!
!=======================================================================
! LECTURE SEQUENTIELLE DU PREMIER FICHIER
!=======================================================================
!
      CALL GET_MESH_TITLE(FFORMAT, NGEO, full_title, IERR)
      CALL CHECK_CALL(IERR, 'LECSEL:GET_MESH_TITLE')
      titre = full_title(1:72)

      CALL GET_DATA_NVAR(FFORMAT, NGEO, NVARIN, IERR)
      CALL CHECK_CALL(IERR, 'LECSEL:GET_DATA_NVAR')

      IF(NVARIN.GT.26) THEN
        write(lu,*) 'nvar > 26 not handled'
        call plante(1)
      endif

      allocate(varunit(nvarin))
      allocate(varname(nvarin))
      CALL get_data_var_list(fformat,ngeo,nvarin,varname,varunit,ierr)
      call check_call(ierr, 'lecsel:get_data_var_list')
      do i=1,nvarin
        texte(i)(1:16) = varname(i)
        texte(i)(17:32) = varunit(i)
      enddo
      deallocate(varunit)
      deallocate(varname)

      call get_mesh_date(fformat,ngeo,datetime,ierr)
      call check_call(ierr, 'lecsel:get_mesh_data')
      date = datetime(1:3)
      time = datetime(4:6)

      call get_mesh_nelem(fformat,ngeo,typ_elem,nelem1,ierr)
      call check_call(ierr, 'get_mesh_nelem:tria')

      call get_mesh_npoin(fformat,ngeo,typ_elem,npoin1,ierr)
      call check_call(ierr, 'get_mesh_npoin:tria')

      call get_mesh_connectivity(fformat,ngeo,typ_elem,ikles,
     &                           nelem1,ndp,ierr)
      call check_call(ierr, 'get_mesh_connectivity:tria')

      call get_bnd_npoin(fformat,ngeo,typ_bnd_elem,nptfr,ierr)
      write(lu,*) 'nptfr from lecsel ', nptfr

      call get_bnd_ipobo(fformat,ngeo,npoin,nptfr,
     &                   typ_bnd_elem,ipobo,ierr)

      call get_mesh_coord(fformat,ngeo,1,2,npoin1,x,ierr)
      call get_mesh_coord(fformat,ngeo,2,2,npoin1,y,ierr)
!
!=======================================================================
! LECTURE SEQUENTIELLE DU SECOND FICHIER EN CAS DE FUSION
!=======================================================================
!
      IF (FUSION) THEN
!
        call get_mesh_nelem(fformat,nfo1,typ_elem,nelem2,ierr)
        call check_call(ierr, 'get_mesh_nelem:tria')

        call get_mesh_npoin(fformat,nfo1,typ_elem,npoin2,ierr)
        call check_call(ierr, 'get_mesh_npoin:tria')
!
        call get_mesh_connectivity(fformat,ngeo,typ_elem,
     &                             ikles(1,NELEM1+1),
     &                             nelem2,ndp,ierr)
        call check_call(ierr, 'get_mesh_connectivity:tria')

        call get_mesh_coord(fformat,ngeo,1,2,npoin2,x(NPOIN1+1),ierr)
        call get_mesh_coord(fformat,ngeo,2,2,npoin2,y(NPOIN1+1),ierr)
!
      ENDIF
!
!=======================================================================
! AFFECTATION DES VALEURS LUES AUX VARIABLES CONCERNEES
!=======================================================================
!
      NEINIT = NELEM
      NPINIT = NPOIN
!
!       INVERSION DE IKLES EN IKLE.
!
      DO I = 1,NDP
        DO IELEM = 1,NELEM1
          IKLE  (IELEM,I) = IKLES(I,IELEM)
          IKINIT(IELEM,I) = IKLES(I,IELEM)
        ENDDO
        IF (FUSION) THEN
           DO IELEM = NELEM1+1,NELEM
             IKLE  (IELEM,I) = IKLES(I,IELEM) + NPOIN1
             IKINIT(IELEM,I) = IKLES(I,IELEM) + NPOIN1
           ENDDO
        ENDIF
      ENDDO
!
      DO I = 1,NPOIN
        XINIT(I) = X(I)
        YINIT(I) = Y(I)
      ENDDO
!
!=======================================================================
!
      RETURN
      END
