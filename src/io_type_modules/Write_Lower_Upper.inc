! Write_Lower_Upper.inc
!**********************************************************************************************************************************
! Write the lower and upper to the data file: Binary or ASCII
!**********************************************************************************************************************************
!
Wlu: If ( IOTD%Binary ) Then
        Write ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) (D%lower(i), D%upper(i), i=1,D%Dimen)
     Else
        Write ( unit=LU, fmt=BOUND_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) (D%lower(i), D%upper(i), i=1,D%Dimen)
     End If Wlu
!
Err1:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Dimension Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err1
!
