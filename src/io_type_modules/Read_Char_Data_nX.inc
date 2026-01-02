! Read_Char_Data_nX.inc
!**********************************************************************************************************************************
! Read the character data array: Binary or ASCII
!**********************************************************************************************************************************
!
     D%Data = ''
!
RDB: If ( IOTD%Binary ) Then
!
RNLB:   Do j = 1, D%N
RDLB:      Do i = D%lower(D%Dimen,j), D%upper(D%Dimen,j)
              Read ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) D%Data(i,j)
           End Do RDLB
        End Do RNLB
!
     Else
!
RNLA:   Do j = 1, D%N
RDLA:      Do i = D%lower(D%Dimen,j), D%upper(D%Dimen,j)
              Read ( unit=LU, fmt=TDATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) D%Data(i,j)
           End Do RDLA
        End Do RNLA
!
     End If RDB
!
Err4:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err4
!
