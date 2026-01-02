! Allocate_Lower_Upper_nX.inc
!**********************************************************************************************************************************
! Allocate the lower and upper arrays
!**********************************************************************************************************************************
!
     Allocate ( D%lower(D%Dimen,D%N), D%upper(D%Dimen,D%N), source=0_ikind, stat=IOSTAT, errmsg=IOMSG )
!
Err1:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Dimension Allocation Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err1
!
