! Write_Lower_Upper_nX.inc
!**********************************************************************************************************************************
! Write the lower and upper to the data file: Binary or ASCII
!**********************************************************************************************************************************
!
Wlu:    If ( IOTD%Binary ) Then
           Write ( unit=LU,                        iostat=IOSTAT, iomsg=IOMSG ) ((D%lower(i,j), D%upper(i,j), i=1,D%Dimen), j=1,D%N)
        Else
           Write ( unit=LU, fmt=BOUND_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) ((D%lower(i,j), D%upper(i,j), i=1,D%Dimen), j=1,D%N)
        End If Wlu
!
Err1:   If ( IOSTAT .ne. 0_ikind ) Then
           Write (*,'(2a,i0,1x,a)') trim(SubProgram), ': Dimension Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
           Error Stop 'Abort Program'
        End If Err1
!
