      MODULE COUPLEPETSC

!----------------------------------------------------------------------

#ifdef HAVE_PETSC
#include "petsc/finclude/petsc.h"
#include "petsc/finclude/petscvec.h"
#include "petsc/finclude/petscksp.h"
#include "petsc/finclude/petscmat.h"
#include "petsc/finclude/petscpc.h"
#include "petsc/finclude/petscsys.h"

      USE petsc
      USE petscsys
      USE petscvec
      USE petscmat
      USE petscksp
      USE petscpc
#endif

      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_PARALLEL
      USE INTERFACE_PARALLEL, ONLY:P_SUM
      USE BIEF_DEF

      IMPLICIT NONE

      PRIVATE
      SAVE
      PUBLIC :: COUPLE_PETSC_INIT, COUPLE_PETSC_SOLVE, COUPLE_PETSC_END

      !Mask used to convert arrays in PETSc numbering to TELEMAC number and vice versa.
      LOGICAL, ALLOCATABLE         :: MASK(:)
      !LOOKUP TABLES
      INTEGER, ALLOCATABLE,TARGET  :: INV_GLOSEG(:,:),INV_GLOPOIN(:,:)
      INTEGER, ALLOCATABLE         :: NR_INV_GLOSEG(:)
      INTEGER                      :: NPOINSTART   

      !Variable to see whether PETSc is used. 
      LOGICAL :: IS_INIT = .FALSE.

      !petsc data structures
#ifdef HAVE_PETSC
      !the arrays ind and indall are both indices to convert TELEMAC numbering to PETSC numbering
      !IND (size npoinloc) contains only nodes that are based on a certain processor (which measn the lowest processid a certain node occurs). 
      !It is used for vectors as well as the diagonal of a matrix
      !INDALL (size npoin)  is only used for the matrix diagonal. it contains the local number for each node on the processor
      !
      PetscInt,ALLOCATABLE         :: IND(:)
      TYPE(BIEF_OBJ)                  INDALL

      !todo: make counter for resuing pc
      PetscBool :: REUSE_PC = .TRUE.
      PetscScalar,ALLOCATABLE :: MATVALS(:)
      TYPE(TVEC) :: XX,BB!,UU
      TYPE(TMAT) :: AA,PP
      TYPE(TKSP) :: MYKSP
      !TYPE(TPC)  :: MYPC
#endif

       !todo think how to use multiple in a single run

!----------------------------------------------------------------------

      CONTAINS

!----------------------------------------------------------------------

      SUBROUTINE COUPLE_PETSC_INIT
     &(PETSCFILE,MESH,NPOINGLB,CFG)

!
!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Initializes a PETSc calculation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out]

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      TYPE(BIEF_FILE), INTENT(IN) :: PETSCFILE
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      TYPE(SLVCFG), INTENT(IN)    :: CFG
      INTEGER, INTENT(IN)         :: NPOINGLB

!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES

#ifdef HAVE_PETSC
      PetscErrorCode   IERR
!      PetscInt,POINTER        :: ICOL(:)
      PetscScalar,ALLOCATABLE :: VALS(:)
!      PetscInt                :: NCOL
      !for some reason, this parameter is not found in petsc.
      !seems like a bug
      !PetscReal,PARAMETER     :: PETSC_UNLIMITED_REAL=1.D4
      DOUBLE PRECISION ,PARAMETER     :: PETSC_UNLIMITED_REAL=1.D4
      INTEGER :: IPOIN,NPOIN,INB,ICOM,IP,NPOINLOC,IER,NPLOC
      INTEGER,POINTER :: NHCOM(:,:)
      INTEGER, ALLOCATABLE :: NPOINALL(:)
!
!======================================================================!
      NPOIN = MESH%NPOIN
      ALLOCATE(MASK(NPOIN),STAT=IER)
      CALL CHECK_ALLOCATE(IER,'COUPLEPETSC::MASK')
      MASK = .TRUE.
        
      IF (NCSIZE.GT.1) THEN
        NHCOM(1:MESH%NH_COM%DIM1,1:MESH%NB_NEIGHB) =>MESH%NH_COM%I
        NPOINLOC = NPOIN
        ALLOCATE(NPOINALL(NCSIZE),STAT=IER)
        CALL CHECK_ALLOCATE(IER,'COUPLEPETSC::NPOINALL')
        ! Determine mask which points to use in PETSc
        ! In PETSc there are no halos.
        ! Listen very carefully, each point is only added once.
        ! Therefore as mask is made excuding boundary points that 
        DO INB = 1,MESH%NB_NEIGHB
          ICOM = MESH%LIST_SEND%I(INB)
          IF (ICOM.LT.IPID) THEN
            NPLOC = MESH%NB_NEIGHB_PT%I(INB)
            DO IP=1,NPLOC
              IPOIN = NHCOM(IP,INB)
              IF (MASK(IPOIN)) THEN
                MASK(IPOIN) = .FALSE.
                NPOINLOC = NPOINLOC-1
              ENDIF
            ENDDO
          ENDIF
        ENDDO
        !Determine startnumber of the index 
        CALL P_ALLGATHER_I([NPOINLOC],1,NPOINALL,1,IER)
        CALL CHECK_CALL(IER,'COUPLEPETSC::ALLGATHER')
        NPOINSTART = 0
        DO IP = 1,IPID
          NPOINSTART=NPOINSTART+NPOINALL(IP)
        ENDDO
!        write (lu,*) 'NPOIN ',npoin,npoinloc,sum(mesh%ifac%i),
!     &   p_sum(npoinloc),npoinglb
!        write (lu,*) 'npoinall: ',npoinall 
      ELSE
        NPOINSTART = 0
        NPOINLOC = NPOIN
      ENDIF

      !initialize petsc
      CALL PetscInitialize(PETSCFILE%TELNAME,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      !initialize matrices and vectors
      ALLOCATE(MATVALS(MESH%MXPTVS),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'MATVALS')
      MATVALS = 0.D0
      ALLOCATE(IND(NPOINLOC),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'IND')
      ALLOCATE(VALS(NPOINLOC),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VALS')
      CALL BIEF_ALLVEC(2,INDALL,'INDALL',NPOIN,1,0,MESH)
           
      !make vector structure
      CALL VecCreate(COMM,BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecCreate BB')
      CALL VecSetSizes(BB,NPOINLOC,NPOINGLB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetSizes BB')
      CALL VecSetFromOptions(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetFromOptions BB')
      !add numbering
      
      IF (NCSIZE.GT.1)THEN
        !Initialize indall to a small negattive value.
        !Then, give it a value on the lowest occuring processor
        !Later, the maximum over all processors is taken such 
        ! that each processor gets the correct index        
        IP = 0 
        DO IPOIN=1,NPOIN
          IF(MASK(IPOIN)) THEN
            IP = IP+1
            IND(IP) = IP+NPOINSTART-1
            INDALL%I(IPOIN) = IND(IP)
         ELSE   
           INDALL%I(IPOIN) = -99         
         ENDIF   
        ENDDO
        CALL PARCOM2I(INDALL%I,INDALL%I,INDALL%I,NPOIN,1,3,1,MESH)
      ELSE
        !ind and indall are the same in serial
        DO IPOIN=1,NPOIN
          IND(IPOIN)  = IPOIN-1
          INDALL%I(IPOIN) = IPOIN-1
        ENDDO
      ENDIF
      do ip=1,npoin
        if (ncsize.gt.1) then
          write(lu,*) ip,mask(ip),mesh%knolg%i(ip),indall%i(ip)
        else
          write(lu,*) ip,mask(ip),ipoin,indall%i(ip)
        endif
        !
      enddo

      
      IF (NCSIZE.GT.1) DEALLOCATE(NPOINALL)
      DO IPOIN=1,NPOINLOC
        VALS(IPOIN) = 0.D0
      ENDDO
      CALL VecSetValues(BB,NPOINLOC,IND,VALS,INSERT_VALUES,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetValues BB')
      CALL VecAssemblyBegin(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecAssemblyBegin BB')
      CALL VecAssemblyEnd(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecAssemblyEnd BB')

      !does it need to be here
      DEALLOCATE(VALS)

      ! copy to other vector
      ! todo: check if duplicate duplicates the structure
      CALL VecDuplicate(BB,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecDuplicate XX')

      !make matrix structure
      CALL MatCreate(COMM,AA,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      CALL MatSetSizes(AA,NPOINLOC,NPOINLOC,NPOINGLB,NPOINGLB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetSizes AA')
      !CALL MatSetType(AA, MatType matype,IERR)
      CALL MatSetFromOptions(AA,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetFromOptions AA')

      CALL COUPLE_PETSC_INV_GLOSEG  (MESH)

      !this probably need to go to the time stepping loop
      ! and it will depend on the type of the matrix. to check
      CALL MatSetOption(AA,MAT_STRUCTURALLY_SYMMETRIC ,.TRUE.,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetOption AA')
      CALL MatSetOption(AA,MAT_STRUCTURAL_SYMMETRY_ETERNAL,.TRUE.,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'MatSetOption AA')


      !CALL MatCreate(COMM,PP,IERR)
      !CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      !CALL MatSetSizes(PP,NPOINGLB,NPOINGLB,NPOIN,NPOIN,IERR)
      !CALL COUPLE_PETSC_CHECK(IERR,'MatSetSizes AA')
      !CALL MatSetType(PP, MatType matype,IERR)
      !CALL MatSetFromOptions(PP,IERR)
      !CALL COUPLE_PETSC_CHECK(IERR,'MatSetFromOptions AA')


      !make linear solver
      CALL KSPCreate(COMM,MYKSP,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPCreate')
      CALL KSPSetOperators(MYKSP,AA,AA,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetOperators')

      !apply default settings, which can be opverwritten in the petsc file
      CALL KSPSetInitialGuessNonzero(MYKSP,.TRUE.,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetInitialGuessNonzero')
      !apply settings from .cas file, which can be opverwriotten in the petsc file)
      CALL KSPGMRESSetRestart(MYKSP,CFG%KRYLOV,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPGMRESSetRestart')
      CALL KSPSetTolerances(MYKSP,CFG%EPS,PETSC_UNLIMITED_REAL,
     &  PETSC_UNLIMITED_REAL ,CFG%NITMAX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetTolerances')

      !todo. try different preprocessor matrix PP
      CALL KSPSetFromOptions(MYKSP,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetFromOptions')

#else
      WRITE(LU,*) 'TRYING TO USE PETSC, WHILE NOT COMPILED WITH PETSC'
      WRITE(LU,*) 'RECOMPILE USING -DPETSC'
      CALL PLANTE(1)
#endif

      IS_INIT = .TRUE.

      END SUBROUTINE

!-----------------------------------------------------------------------


#ifdef HAVE_PETSC
!     *******************************************
      SUBROUTINE COUPLE_PETSC_MAKEMAT(A,AA,MESH)
!     *******************************************



!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Checks a call to PETSc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out]

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      TYPE(tMAT), INTENT(INOUT)     :: AA
      TYPE(BIEF_OBJ), INTENT(IN)    :: A
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
      INTEGER :: NCOL,IPOIN,IPOINGLB,J,IERR,IP
      INTEGER,POINTER  :: ICOL(:)

!
!======================================================================!

      !add diagonal
      IP = 0
      IF (NCSIZE.GT.1) CALL PARCOM(A%D,2,MESH)
      DO IPOIN = 1,MESH%NPOIN
        IF(MASK(IPOIN))THEN
          IP = IP+1
          IPOINGLB = IND(IP)
          CALL MatSetValues(AA,1,[IPOINGLB],
     &    1,[IPOINGLB],[A%D%R(IPOIN)],INSERT_VALUES,IERR)
          CALL COUPLE_PETSC_CHECK(IERR,'MatSetValues AA ')
        ENDIF
      ENDDO
      

      !add off diagonal 1 (symmetric)
      !Note 
      DO IPOIN = 1,MESH%NPOIN
        NCOL = NR_INV_GLOSEG(IPOIN)
        ICOL =>INV_GLOPOIN(1:NCOL,IPOIN)
        DO J = 1,NCOL
          MATVALS(J) = A%X%R(INV_GLOSEG(J,IPOIN))
        ENDDO
        CALL MatSetValues(AA,1,[INDALL%I(IPOIN)],
     &      NCOL,ICOL,MATVALS(1:NCOL),INSERT_VALUES,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatSetValues AA ')
      ENDDO

      !add off diagonal 2 (non-symmetric)
      !todo:
      !todo: block matrix

      CALL MatAssemblyBegin(AA,MAT_FINAL_ASSEMBLY,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'MatAssemblyBegin AA ')
      CALL MatAssemblyEnd  (AA,MAT_FINAL_ASSEMBLY,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'MatAssemblyEnd AA ')

      END SUBROUTINE
#endif

!----------------------------------------------------------------------

#ifdef HAVE_PETSC
!     *******************************************
      SUBROUTINE COUPLE_PETSC_CHECK(IERR,MESSAGE)
!     *******************************************



!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Checks a call to PETSc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out]

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      PetscErrorCode, INTENT(IN) :: IERR
      CHARACTER(LEN=*), INTENT(IN) :: MESSAGE!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES

!
!======================================================================!

        IF (IERR.NE.0) THEN
          WRITE (LU,*) 'ERROR ',IERR, ' WHEN CALLING ', MESSAGE,
     &     'IN COUPLEPETSC'
          !standard petsc error message
          !call PetscErrorF(ierr,__LINE__,__FILE__);
          CALL PLANTE(1)
        ENDIF
      END SUBROUTINE
#endif

!----------------------------------------------------------------------

!     *****************************
      SUBROUTINE COUPLE_PETSC_SOLVE
!     *****************************
     & (A,B,X,INFOGR,MESH)


!***********************************************************************
! bief
!***********************************************************************
!
!>@brief Solves a matrix using petsc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out]

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
      TYPE(BIEF_OBJ), INTENT(IN)    :: A,B
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      TYPE(BIEF_OBJ), INTENT(INOUT) :: X
      LOGICAL, INTENT(IN)           :: INFOGR
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
#ifdef HAVE_PETSC
      PetscErrorCode   IERR
      PetscInt         ITER
      PetscReal        NORM_X,BB2
      PetscScalar, POINTER :: BR(:),XR(:)
      INTEGER IPOIN,IP

!
!======================================================================!
 
      IF (.NOT.IS_INIT) THEN
        WRITE (LU,*) 'COUPLE_PETSC IS NOT INITIALIZED'
        CALL PLANTE(1)
      ENDIF

      !add data to vectors
      CALL VecGetArrayF90(XX,XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayF90 XX')
      IP = 0
      DO IPOIN=1,MESH%NPOIN
        IF (MASK(IPOIN)) THEN
          IP = IP+1        
          XR(IP) = X%R(IPOIN)
         ENDIF 
      ENDDO
      CALL VecRestoreArrayF90(XX, XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArray XX')

      CALL VecGetArrayF90(BB,BR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayF90 BB')
      IF (NCSIZE.GT.1) CALL PARCOM(B,2,MESH)
      IP = 0
      DO IPOIN=1,MESH%NPOIN
        IF (MASK(IPOIN)) THEN
          IP = IP+1
          BR(IP) = B%R(IPOIN)
        ENDIF
      ENDDO
      CALL VecRestoreArrayF90(BB, BR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArray BB')

      !add data to matrix
      CALL COUPLE_PETSC_MAKEMAT(A,AA,MESH)

      !todo add counter for this
      !todo make it work
!      CALL KSPSetReusePreconditioner(MYKSP,REUSE_PC,IERR)
!      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetReusePreconditioner')


      !solve the matrix
      CALL KSPSolve(MYKSP,BB,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSolve')

      !copy data back
      CALL VecGetArrayReadF90(XX,XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayReadF90 XX')
      IP = 0
      DO IPOIN=1,MESH%NPOIN
        IF (MASK(IPOIN)) THEN
          IP = IP+1
          X%R(IPOIN)=XR(IP)
        ELSE
          X%R(IPOIN)=0.D0
        ENDIF        
      ENDDO
      !using petsc, one  and only one of the nodes has a value, 
      !the others were initialized to zero, 
      !so adding them gives back the corrcet value at all pont
      IF (NCSIZE.GT.1) CALL PARCOM(X,2,MESH)
      
      do ipoin = 1,mesh%NPOIN
        if (ncsize.gt.1) then
          write (lu,*) ipoin, mesh%knolg%i(ipoin),x%r(ipoin)
        ELSE
          write (lu,*) ipoin, ipoin,x%r(ipoin)
        endif
      enddo
      
      
      CALL VecRestoreArrayReadF90(XX, XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArrayRead XX')

      IF (INFOGR) THEN
        CALL KSPGetIterationNumber(MYKSP,ITER,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'KSPGetIterationNumber')
        CALL KSPGetResidualNorm(MYKSP,NORM_X,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'KSPGetResidualNorm')
        !It seems the norm in PETSc is the absolute one (not normalized by B).
        !So different from TELEMAC.
        !To think about
        CALL VecNorm(BB,NORM_2,BB2,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'VecNorm BB')
        WRITE (LU,*) 'PETSC: ',ITER, ' ITERATIONS;  RES = ',
     &   NORM_X/BB2
      ENDIF

#else
      WRITE(LU,*) 'TRYING TO USE PETSC, WHILE NOT COMPILED WITH PETSC'
      WRITE(LU,*) 'RECOMPILE USING -DPETSC'
      CALL PLANTE(1)
#endif

      END SUBROUTINE

!----------------------------------------------------------------------

!     ***************************
      SUBROUTINE COUPLE_PETSC_END
!     ***************************


!***********************************************************************
! bief
!***********************************************************************
!
!>@brief finalizes a calculation with PETSc
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!>@param[in,out]

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     USE STATEMENTS
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT VARIABLES
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
#ifdef HAVE_PETSC
      PetscErrorCode   ierr

!
!======================================================================!


      IF (IS_INIT) THEN
        !deallocate petsc data structures
        CALL KSPDestroy(MYKSP,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'KSPDestroy')
        CALL VecDestroy(BB,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'VecDestroy BB')
        CALL VecDestroy(XX,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'VecDestroy XX')
        CALL MatDestroy(AA,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatDestroy AA')
        CALL MatDestroy(PP,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatDestroy PP')

        DEALLOCATE(INV_GLOSEG)
        DEALLOCATE(INV_GLOPOIN)
        DEALLOCATE(NR_INV_GLOSEG)
        DEALLOCATE(MATVALS)
        DEALLOCATE(IND)
        DEALLOCATE(MASK)

        CALL BIEF_DEALLOBJ(INDALL)

        !finalize PETSC
        !TODO: solve issue with this
        CALL PETSCFinalize(IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'PETSCFINALIZE')
        IS_INIT = .FALSE.
      ENDIF

#endif

      END SUBROUTINE

!----------------------------------------------------------------------

!                    *****************************************
                     SUBROUTINE COUPLE_PETSC_INV_GLOSEG (MESH)
!                    *****************************************
!

!
!***********************************************************************
! TELEMAC3D   V7P0                                   09/07/2014
!***********************************************************************
!
!brief    INVERSE LOOKUP TABLE for segments. There are to tables
!         -glopoin_inv (mxptvs,npoin), list of connected nodes to a node
!         -gloseg_inv  (mxptvs,npoin),  list of connected segments to a node
!         -nr gloseg
!
!note    1.)
!
!warning
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TIME          |-->| TIME
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES
      INTEGER  :: IPOIN,J,I1,I2,IERR,ISEG
      INTEGER,POINTER :: GLOSEG(:,:)


!***********************************************************************


      !INVERSE LOOKUP TABLE
      ALLOCATE(NR_INV_GLOSEG(MESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'NR_INV_GLOSEG')
      ALLOCATE(INV_GLOSEG(MESH%MXPTVS,MESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INV_GLOSEG')
      ALLOCATE(INV_GLOPOIN(MESH%MXPTVS,MESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INV_GLOPOIN')


      IF (MESH%TYPELM.NE.10)  THEN
        WRITE (LU,*) 'ONLY FOR TRIANGULAR MESHES'
        CALL PLANTE(1)
      ENDIF

      GLOSEG(1:MESH%NSEG,1:2)=>MESH%GLOSEG%I
      !default values
      INV_GLOSEG = -1
      INV_GLOPOIN = -1
      NR_INV_GLOSEG = 0
      !determining inverse lookup table
      DO ISEG = 1,MESH%NSEG
        I1 = GLOSEG(ISEG,1)
        I2 = GLOSEG(ISEG,2)
        NR_INV_GLOSEG(I1) = NR_INV_GLOSEG(I1)+1
        NR_INV_GLOSEG(I2) = NR_INV_GLOSEG(I2)+1
        IF (NR_INV_GLOSEG(I1).GT.MESH%MXPTVS.OR.
     &      NR_INV_GLOSEG(I2).GT.MESH%MXPTVS) THEN
           WRITE (LU,*) 'TOO MUCH CONNECTIONS IN THE MESH.'
           WRITE (LU,*) 'THIS SHOULD BNEVER HAPPEN.'
           CALL PLANTE(1)
        ENDIF
        INV_GLOPOIN(NR_INV_GLOSEG(I1),I1) = I2
        INV_GLOPOIN(NR_INV_GLOSEG(I2),I2) = I1
        INV_GLOSEG (NR_INV_GLOSEG(I1),I1) = ISEG
        INV_GLOSEG (NR_INV_GLOSEG(I2),I2) = ISEG
      ENDDO

      !PARALLEL CONVERSION
      !INCLUDING CONVERSION TO ZERO BASED COUTING IN PETSC
      DO IPOIN = 1,MESH%NPOIN
        DO J=1,NR_INV_GLOSEG(IPOIN)
          INV_GLOPOIN(J,IPOIN) = INDALL%I(INV_GLOPOIN(J,IPOIN))
        ENDDO
      ENDDO

      END SUBROUTINE

!----------------------------------------------------------------------
      END MODULE

