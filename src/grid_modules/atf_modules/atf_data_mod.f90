Module atf_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: ATF_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type ATF_Data
     Private
     Type ( Real_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_ATF
     Procedure, Public  :: Write_ATF
  End Type ATF_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( ATFD, l )
       Implicit None
       Class ( ATF_Data ),  Intent(inout) :: ATFD
       Integer(KIND=ikind), Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( ATFD, ind, l )
       Implicit None
       Class ( ATF_Data ),  Intent(inout) :: ATFD
       Integer(KIND=ikind), Intent(in)    :: ind
       Integer(KIND=ikind), Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( ATFD, u )
       Implicit None
       Class ( ATF_Data ),  Intent(inout) :: ATFD
       Integer(KIND=ikind), Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( ATFD, ind, u )
       Implicit None
       Class ( ATF_Data ),  Intent(inout) :: ATFD
       Integer(KIND=ikind), Intent(in)    :: ind
       Integer(KIND=ikind), Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( ATFD, data )
       Implicit None
       Class ( ATF_Data ),                          Intent(inout) :: ATFD
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( ATFD, ind, data )
       Implicit None
       Class ( ATF_Data ),  Intent(inout) :: ATFD
       Integer(KIND=ikind), Intent(in)    :: ind
       Real(KIND=rkind),    Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_ATF ( ATFD, IOTD, FILE )
       Implicit None
       Class ( ATF_Data ),       Intent(inout) :: ATFD
       Type ( IO_Type_Data ),    Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE), Intent(in)    :: FILE
     End Subroutine Read_ATF
!
     Module Subroutine Write_ATF ( ATFD, IOTD, FILE, Data )
       Implicit None
       Class ( ATF_Data ),                          Intent(inout) :: ATFD
       Type ( IO_Type_Data ),                       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                    Intent(in)    :: FILE
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_ATF
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module atf_data_mod
