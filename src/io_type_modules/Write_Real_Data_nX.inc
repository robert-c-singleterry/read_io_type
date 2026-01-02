! Write_Real_Data_nX.inc
!**********************************************************************************************************************************
! Write the data to the data file: Binary or ASCII
!**********************************************************************************************************************************
!
WD:  If ( IOTD%Binary ) Then
!
NLB:    Do i = 1, D%N
           Write ( unit=LU,                       iostat=IOSTAT, iomsg=IOMSG ) ( D%Data(D%lower(j,i):D%upper(j,i),i), j=1,D%Dimen )
        End Do NLB
!
     Else
!
NLA:    Do i = 1, D%N
           Write ( unit=LU, fmt=DATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) ( D%Data(D%lower(j,i):D%upper(j,i),i), j=1,D%Dimen )
        End Do NLA
!
     End If WD
!
Err2:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err2
!
