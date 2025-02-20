!== Copyright (C) 2000-2022 EDF-CEREMA ==
!
!   This file is part of MASCARET.
!
!   MASCARET is free software: you can redistribute it and/or modify
!   it under the terms of the GNU General Public License as published by
!   the Free Software Foundation, either version 3 of the License, or
!   (at your option) any later version.
!
!   MASCARET is distributed in the hope that it will be useful,
!   but WITHOUT ANY WARRANTY; without even the implied warranty of
!   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!   GNU General Public License for more details.
!
!   You should have received a copy of the GNU General Public License
!   along with MASCARET.  If not, see <http://www.gnu.org/licenses/>

MODULE M_USER_T
!***********************************************************************
! PROGICIEL : MASCARET      
!
! VERSION : V9P1              EDF-CEREMA
! *********************************************************************
!
!  FONCTION : CREATION D UN OBJET POUR CONTENIR LES INFORMATIONS
!             D UNE SINGULARITE USER
!
!----------------------------------------------------------------------------
!
!   COMMENTAIRES :
!   ------------
!
!   DOCUMENTATION EXTERNE :
!   ---------------------
!
!***********************************************************************

   !=========================== Declarations ==============================
    IMPLICIT NONE
    use M_PRECISION

    ! Definition of possible data types
    INTEGER, PARAMETER :: TYPE_REAL       = 1
    INTEGER, PARAMETER :: TYPE_INTEGER    = 2
    INTEGER, PARAMETER :: TYPE_LOGICAL    = 3
    INTEGER, PARAMETER :: TYPE_STRING     = 4
    INTEGER, PARAMETER :: TYPE_REAL_ARRAY = 5
    INTEGER, PARAMETER :: TYPE_INT_ARRAY  = 6

    ! Structure to store a variable
    TYPE :: VAR_T
        CHARACTER(len=30) :: Name                   ! Variable name
        INTEGER           :: VarType                ! Variable type
        LOGICAL           :: IsAllocated = .FALSE.  ! Indicates whether an array is allocated

        ! User values
        REAL(DOUBLE)      , POINTER     :: RValue => NULL()
        INTEGER           , POINTER     :: IValue => NULL()
        LOGICAL           , POINTER     :: LValue => NULL()
        CHARACTER(len=100), POINTER     :: SValue => NULL()
        REAL(DOUBLE)      , ALLOCATABLE :: RArray(:,:)
        INTEGER           , ALLOCATABLE :: IArray(:,:)

    CONTAINS

        !------------------------------------------------------------------
        ! Allocate the variable based on its type
        !------------------------------------------------------------------
        SUBROUTINE AllocateVariable(Var)
            TYPE(VAR_T), INTENT(INOUT) :: Var

            SELECT CASE (Var%VarType)
            CASE (TYPE_REAL)
                ! Allocate scalar real variable
                IF (.NOT. ALLOCATED(Var%RValue)) THEN
                    ALLOCATE(Var%RValue)
                END IF
            CASE (TYPE_INTEGER)
                ! Allocate scalar integer variable
                IF (.NOT. ALLOCATED(Var%IValue)) THEN
                    ALLOCATE(Var%IValue)
                END IF
            CASE (TYPE_LOGICAL)
                ! Allocate scalar logical variable
                IF (.NOT. ALLOCATED(Var%LValue)) THEN
                    ALLOCATE(Var%LValue)
                END IF
            CASE (TYPE_STRING)
                ! Allocate scalar string variable
                IF (.NOT. ALLOCATED(Var%SValue)) THEN
                    ALLOCATE(Var%SValue)
                END IF
            CASE (TYPE_REAL_ARRAY)
                ! Allocate real array
                IF (.NOT. ALLOCATED(Var%RArray)) THEN
                    ALLOCATE(Var%RArray(:,:))
                END IF
            CASE (TYPE_INT_ARRAY)
                ! Allocate integer array
                IF (.NOT. ALLOCATED(Var%IArray)) THEN
                    ALLOCATE(Var%IArray(:,:))
                END IF
            END SELECT
            Var%IsAllocated = .TRUE.
        END SUBROUTINE AllocateVariable

        !------------------------------------------------------------------
        ! Deallocate the variable based on its type
        !------------------------------------------------------------------
        SUBROUTINE DeallocateVariable(Var, MessageErreur)
            TYPE(VAR_T), INTENT(INOUT)     :: Var
            INTEGER                        :: err=0
            character(LEN=256), INTENT(OUT) :: MessageErreur ! Message d'erreur

            MessageErreur = ''
            SELECT CASE (Var%VarType)
            CASE (TYPE_REAL)
                ! Deallocate scalar real variable
                IF (ALLOCATED(Var%RValue)) THEN
                    DEALLOCATE(Var%RValue, STAT=err)
                END IF
            CASE (TYPE_INTEGER)
                ! Deallocate scalar integer variable
                IF (ALLOCATED(Var%IValue)) THEN
                    DEALLOCATE(Var%IValue, STAT=err)
                END IF
            CASE (TYPE_LOGICAL)
                ! Deallocate scalar logical variable
                IF (ALLOCATED(Var%LValue)) THEN
                    DEALLOCATE(Var%LValue, STAT=err)
                END IF
            CASE (TYPE_STRING)
                ! Deallocate scalar string variable
                IF (ALLOCATED(Var%SValue)) THEN
                    DEALLOCATE(Var%SValue, STAT=err)
                END IF
            CASE (TYPE_REAL_ARRAY)
                ! Deallocate real array
                IF (ALLOCATED(Var%RArray)) THEN
                    DEALLOCATE(Var%RArray, STAT=err)
                END IF
            CASE (TYPE_INT_ARRAY)
                ! Deallocate integer array
                IF (ALLOCATED(Var%IArray)) THEN
                    DEALLOCATE(Var%IArray, STAT=err)
                END IF
            END SELECT
            IF (err /= 0) THEN
                DESALLOUE_SINGULARITE = err
                MessageErreur = 'Unable to deallocate Var%Name'
                return
            ELSE
                Var%IsAllocated = .FALSE.
            endif
        END SUBROUTINE DeallocateVariable
    END TYPE VAR_T

    ! Structure to store a set of user-defined variables
    TYPE :: USER_T
        INTEGER :: NbVars = 0
        TYPE(VAR_T), ALLOCATABLE :: Vars(:)
    END TYPE USER_T

CONTAINS

    !------------------------------------------------------------------ 
    ! ADD A VARIABLE
    !------------------------------------------------------------------
    ! Add a user variable (real)
    SUBROUTINE AddUserVar_Real(UserData, Name, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        REAL(DOUBLE)    , INTENT(IN   ) :: Value
        CALL AddUserVar(UserData, Name, TYPE_REAL, Value)
    END SUBROUTINE AddUserVar_Real

    ! Add a user variable (integer)
    SUBROUTINE AddUserVar_Int(UserData, Name, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: Value
        CALL AddUserVar(UserData, Name, TYPE_INTEGER, Value)
    END SUBROUTINE AddUserVar_Int

    ! Add a user variable (logical)
    SUBROUTINE AddUserVar_Log(UserData, Name, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        LOGICAL         , INTENT(IN   ) :: Value
        CALL AddUserVar(UserData, Name, TYPE_LOGICAL, Value)
    END SUBROUTINE AddUserVar_Log

    ! Add a user variable (string)
    SUBROUTINE AddUserVar_Str(UserData, Name, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        CALL AddUserVar(UserData, Name, TYPE_STRING, Value)
    END SUBROUTINE AddUserVar_Str

    ! Add a user variable (real table)
    SUBROUTINE AddUserVar_TableReal(UserData, Name, Value)
        TYPE(USER_T)    ,              INTENT(INOUT) :: UserData
        CHARACTER(len=*),              INTENT(IN   ) :: Name
        REAL(DOUBLE)    , ALLOCATABLE, INTENT(IN   ) :: Value(:,:)
        CALL AddUserVar(UserData, Name, TYPE_REAL_ARRAY, Value)
    END SUBROUTINE AddUserVar_TableReal

    ! Add a user variable (integer table)
    SUBROUTINE AddUserVar_TableInteger(UserData, Name, Value)
        TYPE(USER_T)    ,              INTENT(INOUT) :: UserData
        CHARACTER(len=*),              INTENT(IN   ) :: Name
        INTEGER         , ALLOCATABLE, INTENT(IN   ) :: Value(:,:)
        CALL AddUserVar(UserData, Name, TYPE_INT_ARRAY, Value)
    END SUBROUTINE AddUserVar_TableInteger

    ! Add a variable
    SUBROUTINE AddUserVar(UserData, Name, VarType, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        TYPE(*)         , INTENT(IN   ) :: Value  
        INTEGER                         :: foundIndex

        ! Check if the variable already exists
        foundIndex = -1
        WHERE (TRIM(UserData%Vars%Name) == TRIM(Name))
            foundIndex = INDEX(TRIM(UserData%Vars%Name), TRIM(Name))
        END WHERE

        IF (foundIndex > 0) THEN ! Modify the variable
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    UserData%Vars(foundIndex)%RValue = Value
                CASE (TYPE_INTEGER)
                    UserData%Vars(foundIndex)%IValue = Value
                CASE (TYPE_LOGICAL)
                    UserData%Vars(foundIndex)%LValue = Value
                CASE (TYPE_STRING)
                    UserData%Vars(foundIndex)%SValue = Value
                CASE (TYPE_REAL_ARRAY)
                        ALLOCATE(UserData%Vars(foundIndex)%RArray(SIZE(RArray,1), SIZE(RArray,2)))
                        UserData%Vars(foundIndex)%RArray = Value
                CASE (TYPE_INT_ARRAY)
                        ALLOCATE(UserData%Vars(foundIndex)%IArray(SIZE(IArray,1), SIZE(IArray,2)))
                        UserData%Vars(foundIndex)%IArray = Value
            END SELECT
        ELSE ! Add a new variable
            UserData%NbVars = UserData%NbVars + 1
            IF (.NOT. ALLOCATED(UserData%Vars)) THEN
                ALLOCATE(UserData%Vars(UserData%NbVars))
            ELSE
                ALLOCATE(UserData%Vars(1:UserData%NbVars))
            END IF
            UserData%Vars(UserData%NbVars)%Name = Name
            UserData%Vars(UserData%NbVars)%VarType = VarType
            UserData%Vars(UserData%NbVars)%IsAllocated = .TRUE.

            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    UserData%Vars(UserData%NbVars)%RValue = VALUE
                CASE (TYPE_INTEGER)
                    UserData%Vars(UserData%NbVars)%IValue = VALUE
                CASE (TYPE_LOGICAL)
                    UserData%Vars(UserData%NbVars)%LValue = VALUE
                CASE (TYPE_STRING)
                    UserData%Vars(UserData%NbVars)%SValue = VALUE
                CASE (TYPE_REAL_ARRAY)
                        ALLOCATE(UserData%Vars(UserData%NbVars)%RArray(SIZE(RArray,1), SIZE(RArray,2)))
                        UserData%Vars(UserData%NbVars)%RArray = Value
                CASE (TYPE_INT_ARRAY)
                        ALLOCATE(UserData%Vars(UserData%NbVars)%IArray(SIZE(IArray,1), SIZE(IArray,2)))
                        UserData%Vars(UserData%NbVars)%IArray = Value
            END SELECT
    END SUBROUTINE AddUserVar


    !------------------------------------------------------------------ 
    ! GET A VARIABLE
    !------------------------------------------------------------------
    ! Get a user variable (real)
    FUNCTION GetUserVar_Real(UserData, Name) RESULT(Value)
        TYPE(USER_T)    , INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE)                 :: Value
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_REAL, Value)
    END FUNCTION GetUserVar_Real
    ! Get a user variable (integer)
    FUNCTION GetUserVar_Int(UserData, Name) RESULT(Value)
        TYPE(USER_T)    , INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER                      :: Value
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_INTEGER, Value)
    END FUNCTION GetUserVar_Int
    ! Get a user variable (logical)
    FUNCTION GetUserVar_Log(UserData, Name) RESULT(Value)
        TYPE(USER_T)    , INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        LOGICAL                      :: Value
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_LOGICAL, Value)
    END FUNCTION GetUserVar_Log
    ! Get a user variable (string)
    FUNCTION GetUserVar_String(UserData, Name) RESULT(Value)
        TYPE(USER_T)    , INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        CHARACTER(len=100)           :: Value
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_STRING, Value)
    END FUNCTION GetUserVar_String
    ! Get a user variable (integer array)
    FUNCTION GetUserVar_Int_Array(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN)     :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER, ALLOCATABLE         :: Value(:,:)
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_INT_ARRAY, Value)
    END FUNCTION GetUserVar_Int_Array
    ! Get a user variable (real array)
    FUNCTION GetUserVar_Real_Array(UserData, Name) RESULT(Value)
        TYPE(USER_T)    , INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE), ALLOCATABLE    :: Value(:,:)
        INTEGER                      :: i
        CALL GetUserVar(UserData, Name, TYPE_REAL_ARRAY, Value)
    END FUNCTION GetUserVar_Real_Array    

        ! Get a variable
    SUBROUTINE GetUserVar(UserData, Name, VarType, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        TYPE(*)         , INTENT(IN   ) :: Value  
        INTEGER                         :: foundIndex


        ! Find the index of the variable with the matching name
        foundIndex = -1
        WHERE (TRIM(UserData%Vars%Name) == TRIM(Name))
            foundIndex = INDEX(TRIM(UserData%Vars%Name), TRIM(Name))
        END WHERE

        ! If found, update the variable
        IF (foundIndex > 0) THEN
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    Value = UserData%Vars(foundIndex)%RValue
                CASE (TYPE_INTEGER)
                    Value = UserData%Vars(foundIndex)%IValue
                CASE (TYPE_LOGICAL)
                    Value = UserData%Vars(foundIndex)%LValue
                CASE (TYPE_STRING)
                    Value = UserData%Vars(foundIndex)%SValue
                CASE (TYPE_REAL_ARRAY)
                    Value = UserData%Vars(foundIndex)%RArray
                CASE (TYPE_INT_ARRAY)
                    Value = UserData%Vars(foundIndex)%IArray
            END SELECT
        ELSE
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    Value = -999.0_DOUBLE
                CASE (TYPE_INTEGER)
                    Value = -999
                CASE (TYPE_LOGICAL)
                    Value = .FALSE.
                CASE (TYPE_STRING)
                    Value = "-999.0"
                CASE (TYPE_REAL_ARRAY)
                    Value = -999.0_DOUBLE
                CASE (TYPE_INT_ARRAY)
                    Value = -999
            END SELECT
            PRINT *, "Error: Variable '", Name, "' not found."
        END IF
    END SUBROUTINE GetUserVar


    !------------------------------------------------------------------ 
    ! SET A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE SetUserVar(UserData, Name, VarType, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        TYPE(*)         , INTENT(IN   ) :: Value  
        INTEGER                         :: foundIndex

        ! Find the index of the variable with the matching name
        foundIndex = -1
        WHERE (TRIM(UserData%Vars%Name) == TRIM(Name))
            foundIndex = INDEX(TRIM(UserData%Vars%Name), TRIM(Name))
        END WHERE

        ! If found, update the variable
        IF (foundIndex > 0) THEN
            SELECT CASE (VarType)
                CASE (TYPE_REAL)
                    UserData%Vars(foundIndex)%RValue = Value
                CASE (TYPE_INTEGER)
                    UserData%Vars(foundIndex)%IValue = Value
                CASE (TYPE_LOGICAL)
                    UserData%Vars(foundIndex)%LValue = Value
                CASE (TYPE_STRING)
                    UserData%Vars(foundIndex)%SValue = Value
                CASE (TYPE_REAL_ARRAY)
                    ALLOCATE(UserData%Vars(foundIndex)%RArray(SIZE(RArray,1), SIZE(RArray,2)))
                    UserData%Vars(foundIndex)%RArray = Value
                CASE (TYPE_INT_ARRAY)
                    ALLOCATE(UserData%Vars(foundIndex)%IArray(SIZE(IArray,1), SIZE(IArray,2)))
                    UserData%Vars(foundIndex)%IArray = Value
            END SELECT
        ELSE
            PRINT *, "Error: Variable '", Name, "' not found."
        END IF
    END SUBROUTINE SetUserVar

END MODULE M_USER_T