! Allocate_5D_Data.inc
!**********************************************************************************************************************************
! Allocate the data array
!**********************************************************************************************************************************
!
     Allocate ( D%Data(D%lower(D%Dimen-4):D%upper(D%Dimen-4), &
                       D%lower(D%Dimen-3):D%upper(D%Dimen-3), &
                       D%lower(D%Dimen-2):D%upper(D%Dimen-2), &
                       D%lower(D%Dimen-1):D%upper(D%Dimen-1), &
                       D%lower(D%Dimen-0):D%upper(D%Dimen-0)), stat=IOSTAT, errmsg=IOMSG )
!
Err3:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Allocation Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err3
!
