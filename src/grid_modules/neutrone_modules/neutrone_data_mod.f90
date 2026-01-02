Module neutrone_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: NeutronE_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type NeutronE_Data
     Private
     Type ( Real_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_NeutronE
     Procedure, Public  :: Write_NeutronE
  End Type NeutronE_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( NED, l )
       Implicit None
       Class ( NeutronE_Data ), Intent(inout) :: NED
       Integer(KIND=ikind),     Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( NED, ind, l )
       Implicit None
       Class ( NeutronE_Data ), Intent(inout) :: NED
       Integer(KIND=ikind),     Intent(in)    :: ind
       Integer(KIND=ikind),     Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( NED, u )
       Implicit None
       Class ( NeutronE_Data ), Intent(inout) :: NED
       Integer(KIND=ikind),     Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( NED, ind, u )
       Implicit None
       Class ( NeutronE_Data ), Intent(inout) :: NED
       Integer(KIND=ikind),     Intent(in)    :: ind
       Integer(KIND=ikind),     Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( NED, data )
       Implicit None
       Class ( NeutronE_Data ),                     Intent(inout) :: NED
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( NED, ind, data )
       Implicit None
       Class ( NeutronE_Data ), Intent(inout) :: NED
       Integer(KIND=ikind),     Intent(in)    :: ind
       Real(KIND=rkind),        Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_NeutronE ( NED, IOTD, FILE )
       Implicit None
       Class ( NeutronE_Data ),  Intent(inout) :: NED
       Type ( IO_Type_Data ),    Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE), Intent(in)    :: FILE
     End Subroutine Read_NeutronE
!
     Module Subroutine Write_NeutronE ( NED, IOTD, FILE, Data )
       Implicit None
       Class ( NeutronE_Data ),                     Intent(inout) :: NED
       Type ( IO_Type_Data ),                       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                    Intent(in)    :: FILE
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_NeutronE
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module neutrone_data_mod
