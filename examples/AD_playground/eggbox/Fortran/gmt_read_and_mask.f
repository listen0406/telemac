
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!! READ GMT FILES (FROM QGIS) TO MASK POINTS DURING CALCULATION in PRIVE%ADR(4)%P%R(N)
!!!!!!!!!!!! 
!!!!!!!!!!!! The file may have multiple polygons
!!!!!!!!!!!! needs at least 1 property which is assumed to contain the seeding values e.g. CostFunc.
!!!!!!!!!!!! The Type of this Property is supposed to be String
!!!!!!!!!!!! Seeding Values are given as Fortran Double e.g. 100.0D0
!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

	  
      SUBROUTINE parse_line_gmt(separator, line, x,y,nr)

      	  implicit none
      
      
	  character(*), intent(in) :: separator, line
	  integer, intent(in) :: nr
	  double precision, intent(inout) :: x(1000), y(1000)

	  integer :: separator_pos
      	  
	  !separator position
	  separator_pos = index(line, separator)  
	
	  ! convert substring into double
	  read (line(:separator_pos-1),'(D16.8)') x(nr)
	  read (line(separator_pos+1:),'(D16.8)') y(nr)
	end subroutine parse_line_gmt
	    
	  
!***********************************************************************
      SUBROUTINE read_gmt( gmtfile, pgon_type, npgon, nvertex, 
     &        cordx,cordy,seedmagnitude,firstpoint )
!***********************************************************************
! TELEMAC2D_AD   V6P2                                   28/01/2016
!***********************************************************************
!
!brief    A GMT file is a GIS file genrated e.g. by QGIS. USED to import 
!+		polygons to mask points for adjoints
!+            
!+            Polygon points are clockwise "cordx,cordy"!
!+            Multiple Polygons possible "npgon"
!+            
!+            Attribute defines the seeding type "pgon_type"
!+            No seeding without attribute "seedmagnitude"
!+            
!+            Use "firstpoint" to understand how many points will follow
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| gmtfile           |<--| The file to read
!| pgon_type         |-->| Attribute Label used to detect seeding type
!| npgon             |-->| Number of Polygons
!| nvertex           |-->| Total Number of Vertices
!| cordx,cordy       |-->| Pgon Point coordinates
!| seedmagnitude     |-->| Magnitude for the seeding
!| firstpoint        |-->| Number of Points that belong together
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!      
	    implicit none
     
	    character(*), intent(in)  ::  gmtfile
	    character(*), intent(out) ::  pgon_type   
	    integer, intent(out)      ::  npgon, nvertex
	    double precision, intent(out) :: cordx(1000),cordy(1000)
	    double precision, intent(out) :: seedmagnitude(1000)
	    double precision, intent(out) :: firstpoint(1000)
	    
	    integer stat, line_nr, nr, j, firstpntofcurrentpgon
	    integer thispgoncount, globalpntcount, i
	    character(80) :: line

		! open file
		open (1, file=gmtfile, status='old', iostat=stat)
		if (stat .ne. 0) then
		  write(*,*) 'File cannot be opened (stopping): ', gmtfile
		  stop
		end if
		write(*,*) 'READING GMT-file ...' 

		! Parse file
		npgon = 0
		line_nr = 0
		globalpntcount = 0
		
		do while (.true.) 
		  read(1, '(A)', end=99) line
		  line_nr = line_nr + 1

		  if (line(1:4).eq.'# @N') then
		    pgon_type = line(5:20)
		    !write(*,*) line_nr, 'Type:', pgon_type
		  elseif (line(1:4).eq.'# @D') then
		    read (line(5:20),'(D16.8)') seedmagnitude(globalpntcount+1)
		    !write(*,*) line_nr, 'SeedMagnitude: ', seedmagnitude(globalpntcount+1)    
		  elseif (line(1:1).eq.'#') then
		    ! write(*,*) line_nr, 'Comment'	    
		  elseif (line(1:1).eq.'>') then
		    ! write(*,*) line_nr, '>'
		    npgon = npgon + 1
		    thispgoncount = 0
		    firstpoint(globalpntcount+1) = 1.D0
		    firstpntofcurrentpgon = globalpntcount+1
		  else 
		    thispgoncount = thispgoncount + 1
		    globalpntcount = globalpntcount + 1
		    firstpoint(firstpntofcurrentpgon) = thispgoncount
		    firstpoint(globalpntcount) = 0.D0
		    seedmagnitude(globalpntcount+1) = 0.D0                        
		    call parse_line_gmt(' ', line, cordx,cordy,globalpntcount)
		    !write(*,*) line_nr, 'Numbers: ', thispgoncount
		  end if

		  end do

 99     CONTINUE		  

		  NVERTEX = globalpntcount
		  
		  ! close file
		close(1)
		write(*,*) 'GMT Read Done...' 
	    
	  
	  end subroutine read_gmt  
	  


!***********************************************************************     

      SUBROUTINE MaskFromGMTFile_v2(GMTFile, pgon_type)

      USE BIEF                      ! Die Bief-Bibliothek enthält eine Funktion INPOLY
      USE DECLARATIONS_TELEMAC2D    ! Enthält die Mesh Informationen ZF & CHESTR

      IMPLICIT NONE

      CHARACTER(LEN=*), INTENT(IN) :: GMTFile
      CHARACTER(LEN=*), INTENT(OUT) :: pgon_type      

      integer stat, line_nr, nr, i,n, j, computed_number, fp, cnt
      integer nvertex, FirstDataline, npgon
      character(80) :: line
  
      double precision :: cordx(1000),cordy(1000)
      double precision :: cx(1000),cy(1000)      
      double precision :: seedmagnitude(1000),firstpoint(1000)      
  
	call read_gmt(GMTFile, pgon_type, npgon, nvertex,
     &	  cordx,cordy, seedmagnitude,firstpoint)
  

	print *, "Mask Polygon read from GMTFile: ", GMTFile
	print *, "i,X,Y,seedmagnitude,firstpoint,npgon,nvertex,pgon_type"
  	do i = 1,nvertex
	  write( *, * ) i, cordx(i), cordy(i),seedmagnitude(i),
     &                 firstpoint(i),npgon,nvertex,pgon_type
	end do       
      
      
 
	PRIVE%ADR(4)%P%R = 0.D0
	
	FP = 1
	!Over All Polygons in Spaghetti Soup
	DO I = 1, NPGON
	
	  !Extract Single Polygons
	  print * , "Masking Polygon Nr.",I
	  cnt = 0
	  DO J = FP, FP+int(firstpoint(FP))-1
	    cnt = cnt+1
	    cx(cnt) = cordx(J)
	    cy(cnt) = cordy(J)
	  ENDDO

	  !MASK IT
	  DO N = 1, NPOIN       						! Für jeden Punkt im Netz
           IF(INPOLY(X(N),Y(N),cx,cy,cnt-1))THEN                                  ! Sollte der Punkt im Polygon liegen, dann  ! MUSS RECHTSDREHEND SEIN!!!!
               print *, " -> Mask Point (-> PRIVE 4) ",trim(GMTFile), N	
               PRIVE%ADR(4)%P%R(N) = seedmagnitude(FP)        			! MASKIERUNG Seeded später alles über 0.D0
           ENDIF
          ENDDO

          FP = FP+int(firstpoint(FP))
          
        ENDDO


       END SUBROUTINE MaskFromGMTFile_v2

      
!***********************************************************************
!***********************************************************************