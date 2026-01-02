! Write_NeutronE_Data_1.inc
!
    Use io_type_data_mod, only : Real_1D_1X_Data
!
!****************************************************************************************************
! Local data
!****************************************************************************************************
!
    Integer(KIND=ikind)               :: i
    Type ( Real_1D_1X_Data ), Target  :: A_t
    Class ( * ),              Pointer :: Data_up
!