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
    INTEGER, PARAMETER :: TYPE_REAL = 1
    INTEGER, PARAMETER :: TYPE_INTEGER = 2
    INTEGER, PARAMETER :: TYPE_LOGICAL = 3
    INTEGER, PARAMETER :: TYPE_STRING = 4
    INTEGER, PARAMETER :: TYPE_REAL_ARRAY = 5
    INTEGER, PARAMETER :: TYPE_INT_ARRAY = 6

    ! Structure to store a variable
    TYPE :: VAR_T
        CHARACTER(len=30) :: Name         ! Variable name
        INTEGER :: VarType                ! Variable type
        LOGICAL :: IsAllocated = .FALSE.  ! Indicates whether an array is allocated

        ! Scalar values
        REAL(8), POINTER   :: RValue => NULL()
        INTEGER, POINTER   :: IValue => NULL()
        LOGICAL, POINTER   :: LValue => NULL()
        CHARACTER(len=100), POINTER :: SValue => NULL()

        ! Dynamic arrays
        REAL(8), ALLOCATABLE :: RArray(:)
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
        REAL(DP), INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_REAL, RValue=Value)
    END SUBROUTINE AddUserVar_Real

    ! Add a user variable (integer)
    SUBROUTINE AddUserVar_Int(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER, INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_INTEGER, IValue=Value)
    END SUBROUTINE AddUserVar_Int

    ! Add a user variable (logical)
    SUBROUTINE AddUserVar_Log(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        LOGICAL, INTENT(IN) :: Value
        CALL AddUserVar(UserData, Name, TYPE_LOGICAL, LValue=Value)
    END SUBROUTINE AddUserVar_Log

    ! Add a user variable (string)
    SUBROUTINE AddUserVar_Str(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name, Value
        CALL AddUserVar(UserData, Name, TYPE_STRING, SValue=Value)
    END SUBROUTINE AddUserVar_Str

    SUBROUTINE AddUserVar_Real_Array(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DOUBLE),ALLOCATABLE INTENT(IN) :: Value(:)
        CALL AddUserVar(UserData, Name, TYPE_REAL_ARRAY, RArray=Value)
    END SUBROUTINE AddUserVar_Real_Array

    SUBROUTINE AddUserVar_Int_Array(UserData, Name, Value)
        TYPE(USER_T), INTENT(INOUT) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        INTEGER,ALLOCATABLE INTENT(IN) :: Value(:)
        CALL AddUserVar(UserData, Name, TYPE_INT_ARRAY, IArray=Value)
    END SUBROUTINE AddUserVar_Int_Array

    !-------------------------------------------------------------------
    ! Function to retrieve a user variable (returns -999 if not found)
    FUNCTION GetUserVar_Real(UserData, Name) RESULT(Value)
        TYPE(USER_T), INTENT(IN) :: UserData
        CHARACTER(len=*), INTENT(IN) :: Name
        REAL(DP) :: Value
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

END MODULE M_USER_T

