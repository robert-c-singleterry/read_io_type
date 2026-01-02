Module hgrid_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: HGrid_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type HGrid_Data
     Private
     Type ( Real_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_HGrid
     Procedure, Public  :: Write_HGrid
  End Type HGrid_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( HD, l )
       Implicit None
       Class ( HGrid_Data ), Intent(inout) :: HD
       Integer(KIND=ikind),  Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( HD, ind, l )
       Implicit None
       Class ( HGrid_Data ), Intent(inout) :: HD
       Integer(KIND=ikind),  Intent(in)    :: ind
       Integer(KIND=ikind),  Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( HD, u )
       Implicit None
       Class ( HGrid_Data ), Intent(inout) :: HD
       Integer(KIND=ikind),  Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( HD, ind, u )
       Implicit None
       Class ( HGrid_Data ), Intent(inout) :: HD
       Integer(KIND=ikind),  Intent(in)    :: ind
       Integer(KIND=ikind),  Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( HD, data )
       Implicit None
       Class ( HGrid_Data ),                        Intent(inout) :: HD
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( HD, ind, data )
       Implicit None
       Class ( HGrid_Data ), Intent(inout) :: HD
       Integer(KIND=ikind),  Intent(in)    :: ind
       Real(KIND=rkind),     Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_HGrid ( HD, IOTD, FILE )
       Implicit None
       Class ( HGrid_Data ),     Intent(inout) :: HD
       Type ( IO_Type_Data ),    Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE), Intent(in)    :: FILE
     End Subroutine Read_HGrid
!
     Module Subroutine Write_HGrid ( HD, IOTD, FILE, Data )
       Implicit None
       Class ( HGrid_Data ),                        Intent(inout) :: HD
       Type ( IO_Type_Data ),                       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                    Intent(in)    :: FILE
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_HGrid
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module hgrid_data_mod
