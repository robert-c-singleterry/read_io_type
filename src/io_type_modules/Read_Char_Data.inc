! Read_Char_Data.inc
!**********************************************************************************************************************************
! Read the data array: Binary or ASCII
!**********************************************************************************************************************************
!
     D%Data = ''
!
RDB: If ( IOTD%Binary ) Then
!
RDLB:   Do i = D%lower(D%Dimen), D%upper(D%Dimen)
           Read ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) D%Data(i)
        End Do RDLB
!
     Else
!
RDLA:   Do i = D%lower(D%Dimen), D%upper(D%Dimen)
           Read ( unit=LU, fmt=TDATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) D%Data(i)
        End Do RDLA
!
     End If RDB
!
Err4:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err4
!
