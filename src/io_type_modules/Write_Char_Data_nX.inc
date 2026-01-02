! Write_Char_Data_nX.inc
!**********************************************************************************************************************************
! Write the character data to the data file: Binary or ASCII
!**********************************************************************************************************************************
!
WDB: If ( IOTD%Binary ) Then
!
WNLB:   Do j = 1, D%N
WDLB:      Do i = D%lower(D%Dimen,j), D%upper(D%Dimen,j)
              Write ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) D%Data(i,j)
           End Do WDLB
        End Do WNLB
!
     Else
!
WNLA:   Do j = 1, D%N
WDLA:      Do i = D%lower(D%Dimen,j), D%upper(D%Dimen,j)
              Write ( unit=LU, fmt=TDATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) trim(D%Data(i,j))
           End Do WDLA
        End Do WNLA
!
     End If WDB
!
Err2:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err2
!
