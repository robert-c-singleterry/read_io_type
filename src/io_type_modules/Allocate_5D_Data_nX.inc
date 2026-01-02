! Allocate_5D_Data_nX.inc
!**********************************************************************************************************************************
! Allocate the data array
!**********************************************************************************************************************************
!
lim: Do i = 1, D%Dimen
        l(i) = minval ( D%lower(i,:) )
        u(i) = maxval ( D%upper(i,:) )
     End Do lim
!
     Allocate ( D%Data(l(D%Dimen-4):u(D%Dimen-4), &
                       l(D%Dimen-3):u(D%Dimen-3), &
                       l(D%Dimen-2):u(D%Dimen-2), &
                       l(D%Dimen-1):u(D%Dimen-1), &
                       l(D%Dimen-0):u(D%Dimen-0),1:D%N), stat=IOSTAT, errmsg=IOMSG )
!
Err3:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Allocation Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err3
!
