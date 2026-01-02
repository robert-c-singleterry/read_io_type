! Write_MEM_Density_Data_1.inc
!
    Use io_type_data_mod, only : Real_1D_nX_Data
!
!****************************************************************************************************
! Local data
!****************************************************************************************************
!
    Integer(KIND=ikind)               :: i, j
    Type ( Real_1D_nX_Data ), Target  :: A_t
    Class ( * ),              Pointer :: Data_up
!