! Deallocate_EME_Densprof_Data.inc
!****************************************************************************************************
! Nullify the pointer and deallocate local data
!****************************************************************************************************
!
    Nullify ( Data_up )
    Deallocate ( A_t%lower, A_t%upper, A_t%Data )
