Module energy_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: Energy_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type Energy_Data
     Private
     Type ( Real_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_Energy
     Procedure, Public  :: Write_Energy
  End Type Energy_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( ED, l )
       Implicit None
       Class ( Energy_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),   Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( ED, ind, l )
       Implicit None
       Class ( Energy_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),   Intent(in)    :: ind
       Integer(KIND=ikind),   Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( ED, u )
       Implicit None
       Class ( Energy_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),   Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( ED, ind, u )
       Implicit None
       Class ( Energy_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),   Intent(in)    :: ind
       Integer(KIND=ikind),   Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( ED, data )
       Implicit None
       Class ( Energy_Data ),                       Intent(inout) :: ED
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( ED, ind, data )
       Implicit None
       Class ( Energy_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),   Intent(in)    :: ind
       Real(KIND=rkind),      Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Energy ( ED, IOTD, FILE )
       Implicit None
       Class ( Energy_Data ),    Intent(inout) :: ED
       Type ( IO_Type_Data ),    Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE), Intent(in)    :: FILE
     End Subroutine Read_Energy
!
     Module Subroutine Write_Energy ( ED, IOTD, FILE, Data )
       Implicit None
       Class ( Energy_Data ),                       Intent(inout) :: ED
       Type ( IO_Type_Data ),                       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                    Intent(in)    :: FILE
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_Energy
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module energy_data_mod
