Module nucfrge_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: NucFrgE_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type NucFrgE_Data
     Private
     Type ( Real_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_NucFrgE
     Procedure, Public  :: Write_NucFrgE
  End Type NucFrgE_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( NFED, l )
       Implicit None
       Class ( NucFrgE_Data ), Intent(inout) :: NFED
       Integer(KIND=ikind),    Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( NFED, ind, l )
       Implicit None
       Class ( NucFrgE_Data ), Intent(inout) :: NFED
       Integer(KIND=ikind),    Intent(in)    :: ind
       Integer(KIND=ikind),    Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( NFED, u )
       Implicit None
       Class ( NucFrgE_Data ), Intent(inout) :: NFED
       Integer(KIND=ikind),    Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( NFED, ind, u )
       Implicit None
       Class ( NucFrgE_Data ), Intent(inout) :: NFED
       Integer(KIND=ikind),    Intent(in)    :: ind
       Integer(KIND=ikind),    Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( NFED, data )
       Implicit None
       Class ( NucFrgE_Data ),                      Intent(inout) :: NFED
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( NFED, ind, data )
       Implicit None
       Class ( NucFrgE_Data ), Intent(inout) :: NFED
       Integer(KIND=ikind),    Intent(in)    :: ind
       Real(KIND=rkind),       Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_NucFrgE ( NFED, IOTD, FILE )
       Implicit None
       Class ( NucFrgE_Data ),   Intent(inout) :: NFED
       Type ( IO_Type_Data ),    Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE), Intent(in)    :: FILE
     End Subroutine Read_NucFrgE
!
     Module Subroutine Write_NucFrgE ( NFED, IOTD, FILE, Data )
       Implicit None
       Class ( NucFrgE_Data ),                      Intent(inout) :: NFED
       Type ( IO_Type_Data ),                       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                    Intent(in)    :: FILE
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_NucFrgE
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module nucfrge_data_mod
