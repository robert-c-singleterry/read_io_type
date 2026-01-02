! Check_Allocated_Lower_Upper_Data.inc
!**********************************************************************************************************************************
! Make sure that lower is not allocated
!**********************************************************************************************************************************
!
Cl:  If ( Allocated ( D%lower ) ) Then
        If ( .not. IOTD%Quite ) Write (*,'(a)') 'Lower already allocated, deallocate'
        Deallocate ( D%lower )
     End If Cl
!
!**********************************************************************************************************************************
! Make sure that upper is not allocated
!**********************************************************************************************************************************
!
Cu:  If ( Allocated ( D%upper ) ) Then
        If ( .not. IOTD%Quite ) Write (*,'(a)') 'Upper already allocated, deallocate'
        Deallocate ( D%upper )
     End If Cu
!
!**********************************************************************************************************************************
! Make sure that Data is not allocated
!**********************************************************************************************************************************
!
Cd:  If ( Allocated ( D%Data ) ) Then
        If ( .not. IOTD%Quite ) Write (*,'(a)') 'Data already allocated, deallocate'
        Deallocate ( D%Data )
     End If Cd
!
