! Write_Real_Data.inc
!**********************************************************************************************************************************
! Write the data to the data file: Binary or ASCII
!**********************************************************************************************************************************
!
WD:  If ( IOTD%Binary ) Then
        Write ( unit=LU,                       iostat=IOSTAT, iomsg=IOMSG ) D%Data
     Else
        Write ( unit=LU, fmt=DATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) D%Data
     End If WD
!
Err2:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err2
!
