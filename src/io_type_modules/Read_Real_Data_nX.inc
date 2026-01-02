! Read_Real_Data_nX.inc
!**********************************************************************************************************************************
! Read the data array: Binary or ASCII
!**********************************************************************************************************************************
!
     D%Data = 0.0_rkind
!
RD:  If ( IOTD%Binary ) Then
!
NLB:    Do i = 1, D%N
ZIfB:      If ( .not. ( D%lower(D%Dimen,i) .eq. 0  .and.  D%lower(D%Dimen,i) .eq. D%upper(D%Dimen,i) ) ) Then
              Read ( unit=LU,                       iostat=IOSTAT, iomsg=IOMSG ) ( D%Data(D%lower(j,i):D%upper(j,i),i), j=1,D%Dimen )
           End If ZIfB
        End Do NLB
!
     Else
!
NLA:    Do i = 1, D%N
ZIfA:       If ( .not. ( D%lower(D%Dimen,i) .eq. 0  .and.  D%lower(D%Dimen,i) .eq. D%upper(D%Dimen,i) ) ) Then
              Read ( unit=LU, fmt=DATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) ( D%Data(D%lower(j,i):D%upper(j,i),i), j=1,D%Dimen )
           End If ZIfA
        End Do NLA
!
     End If RD
!
Err4:If ( IOSTAT .ne. 0_ikind ) Then
        Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Data Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
        Error Stop 'Abort Program'
     End If Err4
!
