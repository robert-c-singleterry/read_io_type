! Write_MEM_Densprof_Data_1.inc
!
    Use io_type_data_mod, only : Char_1D_1X_Data
!
!****************************************************************************************************
! Local data
!****************************************************************************************************
!
    Integer(KIND=ikind)               :: i
    Type ( Char_1D_1X_Data ), Target  :: A_t
    Class ( * ),              Pointer :: Data_up
!