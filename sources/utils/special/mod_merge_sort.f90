!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@brief This module implements the merge sort algorithm.
!
!! Merge sort divides the input array into two halves that are
!! recursively sorted and merged.
!! Taken from https://stackoverflow.com/a/44242476
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
MODULE MOD_MERGE_SORT

  USE DECLARATIONS_SPECIAL

  IMPLICIT NONE

  PRIVATE
  PUBLIC :: MERGE_SORT

CONTAINS
  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  !>@brief Recursive merge sort routine that performs very fast sorting
  !! of an array of integers, without any additional copy.
  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  !>@param[in] ARRAY Input array to be sorted
  !>@param[in] LEFT Beginning index for the left half
  !>@param[in] RIGHT End index for the right half
  !>@param[out] SORTED_ARRAY Output sorted array
  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  RECURSIVE SUBROUTINE MERGE_SORT(ARRAY, LEFT, RIGHT, SORTED_ARRAY)
    INTEGER(KIND=K8), INTENT(INOUT) :: ARRAY(:), SORTED_ARRAY(:)
    INTEGER, INTENT(IN) :: LEFT, RIGHT
    INTEGER :: MIDDLE
    ! Check if the array is already sorted. This is the case if run size = 1
    IF (RIGHT - LEFT < 2) THEN
      RETURN
    ELSE
      ! Split longer runs into halves
      MIDDLE = (RIGHT + LEFT) / 2
      ! Recursively sort both halves from sorted_array into array
      CALL MERGE_SORT(SORTED_ARRAY, LEFT, MIDDLE, ARRAY)
      CALL MERGE_SORT(SORTED_ARRAY, MIDDLE, RIGHT, ARRAY)
      ! Merge sorted runs from array into sorted_array
      CALL MERGE(ARRAY, LEFT, MIDDLE, RIGHT, SORTED_ARRAY)
    ENDIF
  END SUBROUTINE MERGE_SORT

  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  !>@brief Merge two sorted halves of an array
  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  !>@param[in] ARRAY Input array to be sorted
  !>@param[in] LEFT Beginning index for the left half
  !>@param[in] RIGHT End index for the right half
  !>@param[out] SORTED_ARRAY Output sorted array
  !~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  SUBROUTINE MERGE(ARRAY, LEFT, MIDDLE, RIGHT, SORTED_ARRAY)
    INTEGER(KIND=K8), INTENT(INOUT) :: ARRAY(:), SORTED_ARRAY(:)
    INTEGER, INTENT(IN) ::LEFT, MIDDLE, RIGHT
    INTEGER :: KX, KY, KZ
    KY = LEFT
    KZ = MIDDLE
    ! While there are elements in the left or right runs...
    DO KX = LEFT, RIGHT-1
      ! If left run head exists and is <= existing right run head
      IF (KY.LT.MIDDLE.AND.(KZ.GE.RIGHT.OR.ARRAY(KY).LE.ARRAY(KZ))) THEN
        SORTED_ARRAY(KX) = ARRAY(KY)
        KY = KY + 1
      ELSE
        SORTED_ARRAY(KX) = ARRAY(KZ)
        KZ = KZ + 1
      END IF
    END DO
  END SUBROUTINE MERGE

END MODULE MOD_MERGE_SORT
