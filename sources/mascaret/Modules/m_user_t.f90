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
        CHARACTER(len=30) :: Name         ! Variable name
        INTEGER :: VarType                ! Variable type
        LOGICAL :: IsAllocated = .FALSE.  ! Indicates whether an array is allocated

        ! Scalar values
        REAL(DOUBLE), POINTER   :: RValue => NULL()
        INTEGER, POINTER   :: IValue => NULL()
        LOGICAL, POINTER   :: LValue => NULL()
        CHARACTER(len=100), POINTER :: SValue => NULL()

        ! Dynamic arrays
        REAL(DOUBLE), ALLOCATABLE :: RArray(:)
        INTEGER, ALLOCATABLE :: IArray(:)

    CONTAINS
        PROCEDURE :: AllocateVariable
        PROCEDURE :: DeallocateVariable
    END TYPE VAR_T

    ! Structure to store a set of user-defined variables
    TYPE :: USER_T
        INTEGER :: NbVars = 0
        TYPE(VAR_T), ALLOCATABLE :: Vars(:)
    END TYPE USER_T

CONTAINS

    !-------------------------------------------------------------------
    ! Add a user variable (real)
    SUBROUTINE AddUserVar_Real(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE), INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_REAL, Value)
    END SUBROUTINE AddUserVar_Real

    ! Add a user variable (integer)
    SUBROUTINE AddUserVar_Int(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER, INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_INTEGER, Value)
    END SUBROUTINE AddUserVar_Int

    ! Add a user variable (logical)
    SUBROUTINE AddUserVar_Log(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        LOGICAL, INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_LOGICAL, Value)
    END SUBROUTINE AddUserVar_Log

    ! Add a user variable (string)
    SUBROUTINE AddUserVar_Str(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name, Value
        CALL AddUserVar(UserData, Name, TYPE_STRING, Value)
    END SUBROUTINE AddUserVar_Str

    ! Add a user variable (real table)
    SUBROUTINE AddUserVar_TableReal(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE), ALLOCATABLE, INTENT(IN) :: Value(:)
        CALL AddUserVar(UserData, Name, TYPE_REAL_ARRAY, Value)
    END SUBROUTINE AddUserVar_TableReal

        ! Add a user variable (integer table)
    SUBROUTINE AddUserVar_TableInteger(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER, ALLOCATABLE, INTENT(IN) :: Value(:)
        CALL AddUserVar(UserData, Name, TYPE_INT_ARRAY, Value)
    END SUBROUTINE AddUserVar_TableInteger

    !------------------------------------------------------------------ 
    ! ADD A VARIABLE
    !------------------------------------------------------------------
    SUBROUTINE AddUserVar(UserData, Name, VarType, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        TYPE(*)         , INTENT(IN   ) :: Value  
        INTEGER                         :: i

        ! Check if the variable already exists
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name)) THEN
                SELECT CASE (VarType)
                    CASE (TYPE_REAL)
                        UserData%Vars(i)%RValue = VALUE
                    CASE (TYPE_INTEGER)
                        UserData%Vars(i)%IValue = VALUE
                    CASE (TYPE_LOGICAL)
                        UserData%Vars(i)%LValue = VALUE
                    CASE (TYPE_STRING)
                        UserData%Vars(i)%SValue = VALUE
                END SELECT
                RETURN
            END IF
        END DO

        ! Add a new variable
        UserData%NbVars = UserData%NbVars + 1
        IF (.NOT. ALLOCATED(UserData%Vars)) THEN
            ALLOCATE(UserData%Vars(UserData%NbVars))
        ELSE
            ALLOCATE(UserData%Vars(1:UserData%NbVars))
        END IF

        UserData%Vars(UserData%NbVars)%Name = Name
        UserData%Vars(UserData%NbVars)%VarType = VarType
        UserData%Vars(UserData%NbVars)%IsAllocated = .FALSE.

        SELECT CASE (VarType)
            CASE (TYPE_REAL)
                UserData%Vars(UserData%NbVars)%RValue = VALUE
            CASE (TYPE_INTEGER)
                UserData%Vars(UserData%NbVars)%IValue = VALUE
            CASE (TYPE_LOGICAL)
                UserData%Vars(UserData%NbVars)%LValue = VALUE
            CASE (TYPE_STRING)
                UserData%Vars(UserData%NbVars)%SValue = VALUE
        END SELECT
    END SUBROUTINE AddUserVar
    !-------------------------------------------------------------------
    ! Function to retrieve a user variable (returns -999 if not found)
    FUNCTION GetUserVar_Real(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE) :: Value
        INTEGER :: i

        Value = -999.0_DP
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_REAL) THEN
                Value = UserData%Vars(i)%RValue
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_Real

    FUNCTION GetUserVar_Int(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER :: Value
        INTEGER :: i

        Value = -999
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_INTEGER) THEN
                Value = UserData%Vars(i)%IValue
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_Int

    FUNCTION GetUserVar_Log(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        LOGICAL :: Value
        INTEGER :: i

        Value = .FALSE.
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_LOGICAL) THEN
                Value = UserData%Vars(i)%LValue
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_Log

    FUNCTION GetUserVar_String(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        CHARACTER(len=100) :: Value
        INTEGER :: i

        Value = "-999.0"
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_STRING) THEN
                Value = UserData%Vars(i)%SValue
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_String

    FUNCTION GetUserVar_Int_Array(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER, ALLOCATABLE :: Value(:)
        INTEGER :: i

        Value = -999
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_INT_ARRAY) THEN
                Value = UserData%Vars(i)%IArray
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_Int_Array

    FUNCTION GetUserVar_Real_Array(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE), ALLOCATABLE :: Value(:)
        INTEGER :: i

        Value = -999.0_DP
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name) .AND. &
                UserData%Vars(i)%VarType == TYPE_REAL_ARRAY) THEN
                Value = UserData%Vars(i)%RArray
                RETURN
            END IF
        END DO
    END FUNCTION GetUserVar_Real_Array    


    !------------------------------------------------------------------ 
    ! SET A VARIABLE
    !------------------------------------------------------------------
    
    SUBROUTINE SetUserVar(UserData, Name, VarType, Value)
        TYPE(USER_T)    , INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN   ) :: Name
        INTEGER         , INTENT(IN   ) :: VarType
        TYPE(*)         , INTENT(IN   ) :: Value  
        INTEGER                         :: i

        ! Check if the variable exists
        DO i = 1, UserData%NbVars
            IF (TRIM(UserData%Vars(i)%Name) == TRIM(Name)) THEN
                SELECT CASE (VarType)
                    CASE (TYPE_REAL)
                        UserData%Vars(i)%RValue = Value
                    CASE (TYPE_INTEGER)
                        UserData%Vars(i)%IValue = Value
                    CASE (TYPE_LOGICAL)
                        UserData%Vars(i)%LValue = Value
                    CASE (TYPE_STRING)
                        UserData%Vars(i)%SValue = Value
                    CASE (TYPE_REAL_ARRAY)
                        ALLOCATE(UserData%Vars(i)%RArray(SIZE(RArray,1), SIZE(RArray,2)))
                        UserData%Vars(i)%RArray = Value
                    CASE (TYPE_INT_ARRAY)
                        ALLOCATE(UserData%Vars(i)%IArray(SIZE(IArray,1), SIZE(IArray,2)))
                        UserData%Vars(i)%IArray = Value
                END SELECT
                RETURN
            END IF
        END DO

        ! If the variable doesn't exist, print an error (or handle it as needed)
        PRINT *, "Error: Variable '", Name, "' not found."
    END SUBROUTINE SetUserVar
END MODULE M_USER_T

