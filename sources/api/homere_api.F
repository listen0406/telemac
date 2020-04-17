      PROGRAM HOMERE_API
        use interface_hermes
        use utils_serafin
        implicit none

        character(len=250) file_name
        character(len=8) :: fformat = "SERAFIN "
        character(len=9) :: openmode = "READWRITE"
        character(len=80) title
        integer :: file_id, ierr, srf_id
        integer tag
        INTEGER(KIND=K8) :: MY_POS

        read(5,'(A)') file_name

        call open_mesh(fformat, file_name, file_id, openmode, ierr)
        if (ierr.ne.0) call plante(1)

        call get_mesh_title(fformat, file_id, title, ierr)
        if (ierr.ne.0) call plante(1)

        TITLE(72:80) = fformat

        CALL GET_OBJ(HASH,FILE_ID,SRF_ID,IERR)
        if (ierr.ne.0) call plante(1)
        TAG = 80 ! 80 CHARCATERS

        MY_POS = SRF_OBJ_TAB(SRF_ID)%POS_TITLE
        WRITE(FILE_ID,POS=MY_POS,IOSTAT=IERR) TAG,TITLE,TAG
        IF(IERR.NE.0) THEN
          ERROR_MESSAGE = 'ERROR IN '//
     &         TRIM(SRF_OBJ_TAB(SRF_ID)%FILE_NAME)//': '//
     &         'SET_HEADER_SRF:WRITE:TITLE'
          CALL PLANTE(1)
        ENDIF

        call close_mesh(fformat, file_id, ierr)
        if (ierr.ne.0) call plante(1)

      END PROGRAM HOMERE_API
