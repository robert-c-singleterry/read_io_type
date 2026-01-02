! Read_Real_Data.inc
!**********************************************************************************************************************************
! Read the data array: Binary or ASCII
!**********************************************************************************************************************************
!
     D%Data = 0.0_rkind
!
RD:  If ( IOTD%Binary ) Then
        Read ( unit=LU,                       iostat=IOSTAT, iomsg=IOMSG ) D%Data
     Else
        Read ( unit=LU, fmt=DATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) D%Data
     End If RD
!
Err4:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err4
!
