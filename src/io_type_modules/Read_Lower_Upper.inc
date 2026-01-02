! Read_Lower_Upper.inc
!**********************************************************************************************************************************
! Read the lower and upper arrays from the data file: Binary or ASCII
!**********************************************************************************************************************************
!
Bif: If ( IOTD%Binary ) Then
        Read ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) (D%lower(i), D%upper(i), i=1,D%Dimen)
     Else
        Read ( unit=LU, fmt=BOUND_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) (D%lower(i), D%upper(i), i=1,D%Dimen)
     End If Bif
!
Err2:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Dimension Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err2
!