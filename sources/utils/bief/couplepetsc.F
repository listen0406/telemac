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
      USE BIEF_DEF
      
      IMPLICIT NONE
          
      PRIVATE
      SAVE
      PUBLIC :: COUPLE_PETSC_INIT, COUPLE_PETSC_SOLVE, COUPLE_PETSC_END
      
      !LOOKUP TABLES
      INTEGER, ALLOCATABLE,TARGET  :: INV_GLOSEG(:,:),INV_GLOPOIN(:,:)
      INTEGER, ALLOCATABLE         :: NR_INV_GLOSEG(:)
      INTEGER, PARAMETER           :: MAXCONNECT = 20
      PetscInt,ALLOCATABLE         :: IND(:)
      
      
      
      LOGICAL :: IS_INIT = .FALSE.
      
      !petsc data structures
#ifdef HAVE_PETSC      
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
      CHARACTER(*), INTENT(IN)    :: PETSCFILE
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
      INTEGER :: IPOIN,NPOIN 

!
!======================================================================!
      
      !initialize petsc
      CALL PetscInitialize(PETSCFILE,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      !initialize matrices and vectors
      NPOIN = MESH%NPOIN
      ALLOCATE(MATVALS(MAXCONNECT),STAT=IERR) 
      CALL CHECK_ALLOCATE(IERR,'MATVALS')
      MATVALS = 0.D0
      ALLOCATE(IND(NPOIN),STAT=IERR) 
      CALL CHECK_ALLOCATE(IERR,'IND')
      ALLOCATE(VALS(NPOIN),STAT=IERR) 
      CALL CHECK_ALLOCATE(IERR,'VALS')
      
      
      !make vector structure
      CALL VecCreate(COMM,BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecCreate BB')
      CALL VecSetSizes(BB,NPOINGLB,NPOIN,IERR)      
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetSizes BB')      
      CALL VecSetFromOptions(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetFromOptions BB')
      !add numbering
      IF (NCSIZE.GT.1)THEN
        DO IPOIN=1,NPOIN
          IND(IPOIN)  = MESH%KNOLG%I(IPOIN)-1
        ENDDO
      ELSE
        DO IPOIN=1,NPOIN
          IND(IPOIN)  = IPOIN-1
        ENDDO      
      ENDIF      
      DO IPOIN=1,NPOIN
        VALS(IPOIN) = 0.D0
      ENDDO
      CALL VecSetValues(BB,NPOIN,IND,VALS,INSERT_VALUES,IERR) 
      CALL COUPLE_PETSC_CHECK(IERR,'VecSetValues BB')
      CALL VecAssemblyBegin(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecAssemblyBegin BB')
      CALL VecAssemblyEnd(BB,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecAssemblyEnd BB')
      
      !does it need to be here
      DEALLOCATE(VALS)

      ! copy to other vector
      ! todo: check if dupplicate dupplicates the structure
      CALL VecDuplicate(BB,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'VecDuplicate XX')
            
      !make matrix structure
      CALL MatCreate(COMM,AA,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'PetscInitialize')
      CALL MatSetSizes(AA,NPOINGLB,NPOINGLB,NPOIN,NPOIN,IERR)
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
      
!----------------------------------------------------------------------          
      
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
      INTEGER :: NCOL,IPOIN,IPOINGLB,J,IERR
      INTEGER,POINTER  :: ICOL(:),IPOIN_PETSC(:)

!
!======================================================================!        
        
      !add diagonal
      DO IPOIN = 1,MESH%NPOIN
        IPOINGLB = IND(IPOIN)-1
        CALL MatSetValues(AA,1,[IPOINGLB],
     &    1,[IPOINGLB],[A%D%R(IPOIN)],INSERT_VALUES,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatSetValues AA')
        !todo: rethink error check.
      ENDDO      

      
      !add off diagonal 1 (symmetric)
      DO IPOIN = 1,MESH%NPOIN
        NCOL = NR_INV_GLOSEG(IPOIN)
        ICOL =>INV_GLOPOIN(1:NCOL,IPOIN)
        DO J = 1,NCOL
          MATVALS(J) = A%X%R(INV_GLOSEG(J,IPOIN))
        ENDDO  
        CALL MatSetValues(AA,1,[IND(IPOIN)-1],
     &    NCOL,ICOL,MATVALS(1:NCOL),INSERT_VALUES,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'MatSetValues AA')
      ENDDO
      
      !add off diagonal 2 (non-symmetric)
      !todo:
      
      CALL MatAssemblyBegin(AA,MAT_FINAL_ASSEMBLY,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'MatAssemblyBegin AA')
      CALL MatAssemblyEnd  (AA,MAT_FINAL_ASSEMBLY,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'MatAssemblyEnd AA')
      
      END SUBROUTINE
#endif
      
!----------------------------------------------------------------------          
      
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
      PetscReal        NORM
      PetscScalar, POINTER :: BR(:),XR(:)
      INTEGER :: IPOIN

!
!======================================================================!     
      
      IF (.NOT.IS_INIT) THEN
        WRITE (LU,*) 'COUPLE_PETSC IS NOT INITIALIZED'
        CALL PLANTE(1)
      ENDIF
      
      !add data to vectors
      CALL VecGetArrayF90(XX,XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayF90 XX')           
      DO IPOIN=1,MESH%NPOIN
        XR(IPOIN) = X%R(IPOIN)  
      ENDDO
      CALL VecRestoreArrayF90(XX, XR,IERR);    
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArray XX')           
      
      CALL VecGetArrayF90(BB,BR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayF90 BB')           
      DO IPOIN=1,MESH%NPOIN
        BR(IPOIN) = B%R(IPOIN)  
      ENDDO
      CALL VecRestoreArrayF90(BB, BR,IERR);    
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArray BB')           
        
      !add data to matrix
      CALL COUPLE_PETSC_MAKEMAT(A,AA,MESH)
        
      !todo add counter for this
      CALL KSPSetReusePreconditioner(MYKSP,REUSE_PC,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSetReusePreconditioner')
      
      
      !solve the matrix
      CALL KSPSolve(MYKSP,BB,XX,IERR)
      CALL COUPLE_PETSC_CHECK(IERR,'KSPSolve')
      
      !copy data back
      CALL VecGetArrayReadF90(XX,XR,IERR);
      CALL COUPLE_PETSC_CHECK(IERR,'VecGetArrayReadF90 XX')           
      DO IPOIN=1,MESH%NPOIN
        X%R(IPOIN)=XR(IPOIN)
      ENDDO
      CALL VecRestoreArrayReadF90(XX, XR,IERR);    
      CALL COUPLE_PETSC_CHECK(IERR,'VecRestoreArrayRead XX')           

      
      IF (INFOGR) THEN
        !CALL VecAXPY(xx,neg_one,u,ierr)
        CALL VecNorm(XX,NORM_2,NORM,IERR)
        CALL KSPGetIterationNumber(MYKSP,ITER,IERR)
        CALL COUPLE_PETSC_CHECK(IERR,'KSPGetIterationNumber')     
        WRITE (LU,*) 'PETSC: ',ITER, ' iterations;  res = ',NORM        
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
        CALL COUPLE_PETSC_CHECK(IERR,'MatDestroy AA')      
        
        DEALLOCATE(INV_GLOSEG)
        DEALLOCATE(INV_GLOPOIN)
        DEALLOCATE(NR_INV_GLOSEG)
        DEALLOCATE(MATVALS)  
        DEALLOCATE(IND)        
        
        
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
!         -glopoin_inv (maxconnect,npoin), list of connected nodes to a node
!         -gloseg_inv (maxconnect,npoin), list of segment numbers to a node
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
      ALLOCATE(INV_GLOSEG(MAXCONNECT,MESH%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'INV_GLOSEG')
      ALLOCATE(INV_GLOPOIN(MAXCONNECT,MESH%NPOIN),STAT=IERR)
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
        IF (NR_INV_GLOSEG(I1).GT.MAXCONNECT.OR. 
     &      NR_INV_GLOSEG(I2).GT.MAXCONNECT) THEN
           WRITE (LU,*) 'TOO MUCH CONNECTIONS IN THE MESH.'
           WRITE (LU,*) 'YOU MADE A CRAPPY MESH.'
           WRITE (LU,*) 'MAKE A BETTER ONE'
           CALL PLANTE(1)
        ENDIF
        INV_GLOSEG(NR_INV_GLOSEG(I1),I1) = I2
        INV_GLOSEG(NR_INV_GLOSEG(I2),I2) = I1
        INV_GLOPOIN(NR_INV_GLOSEG(I1),I1) = ISEG
        INV_GLOPOIN(NR_INV_GLOSEG(I2),I2) = ISEG
      ENDDO

      !PARALLEL CONVERSION
      !INCLUDING CONVERSION TO ZERO BASED COUTING IN PETSC
      IF (NCSIZE.GT.1) THEN
        DO IPOIN = 1,MESH%NPOIN
          DO J=1,NR_INV_GLOSEG(IPOIN)
            INV_GLOSEG(J,IPOIN) = MESH%KNOLG%I(INV_GLOSEG(J,IPOIN))-1
          ENDDO
        ENDDO  
      ELSE
        DO IPOIN = 1,MESH%NPOIN
          DO J=1,NR_INV_GLOSEG(IPOIN)
            INV_GLOSEG(J,IPOIN) = INV_GLOSEG(J,IPOIN)-1
          ENDDO
        ENDDO        
      ENDIF

      END SUBROUTINE

!----------------------------------------------------------------------      
      END MODULE
      
