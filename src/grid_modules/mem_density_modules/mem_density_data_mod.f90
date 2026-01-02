Module mem_density_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Real_1D_nX_Data
!
  Implicit None
!
  Private
  Public :: MEM_Density_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type MEM_Density_Data
     Type ( Real_1D_nX_Data ), Private :: Data
  Contains
!
     Procedure, Public  :: set_N
     Procedure, Public  :: get_N
!
     Procedure, Private ::                  get_lower_array, get_lower_element
     Generic,   Public  :: get_lower     => get_lower_array, get_lower_element
     Procedure, Private ::                  get_upper_array, get_upper_element
     Generic,   Public  :: get_upper     => get_upper_array, get_upper_element
     Procedure, Private ::                  get_data_array,  get_data_array_n,  get_data_element
     Generic,   Public  :: get_data      => get_data_array,  get_data_array_n,  get_data_element
!
     Procedure, Public  :: Read_MEM_Density
     Procedure, Public  :: Write_MEM_Density
!
  End Type MEM_Density_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_N ( MEMDD, N )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Integer(KIND=ikind),        Intent(in)    :: N
     End Subroutine set_N
!
     Module Function get_N ( MEMDD ) Result ( N )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Integer(KIND=ikind)                       :: N
     End Function get_N
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( MEMDD, l )
       Implicit None
       Class ( MEM_Density_Data ),                       Intent(inout) :: MEMDD
       Integer(KIND=ikind), Allocatable, Dimension(:,:), Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( MEMDD, Dimen, N, l )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Integer(KIND=ikind),        Intent(in)    :: Dimen, N
       Integer(KIND=ikind),        Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( MEMDD, u )
       Implicit None
       Class ( MEM_Density_Data ),                       Intent(inout) :: MEMDD
       Integer(KIND=ikind), Allocatable, Dimension(:,:), Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( MEMDD, Dimen, N, u )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Integer(KIND=ikind),        Intent(in)    :: Dimen, N
       Integer(KIND=ikind),        Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( MEMDD, data )
       Implicit None
       Class ( MEM_Density_Data ),                    Intent(inout) :: MEMDD
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_array_n ( MEMDD, N, data )
       Implicit None
       Class ( MEM_Density_Data ),                  Intent(inout) :: MEMDD
       Integer(KIND=ikind),                         Intent(in)    :: N
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array_n
!
     Module Subroutine get_data_element ( MEMDD, Dimen, N, data )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Integer(KIND=ikind),        Intent(in)    :: Dimen, N
       Real(KIND=rkind),           Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_MEM_Density ( MEMDD, IOTD, FILE, N )
       Implicit None
       Class ( MEM_Density_Data ), Intent(inout) :: MEMDD
       Type ( IO_Type_Data ),      Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),   Intent(in)    :: FILE
       Integer(KIND=ikind),        Intent(in)    :: N
     End Subroutine Read_MEM_Density
!
     Module Subroutine Write_MEM_Density ( MEMDD, IOTD, FILE, N, Lower, Upper, Data )
       Implicit None
       Class ( MEM_Density_Data ),                       Intent(inout) :: MEMDD
       Type ( IO_Type_Data ),                            Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                         Intent(in)    :: FILE
       Integer(KIND=ikind),                              Intent(in)    :: N
       Integer(KIND=ikind), Allocatable, Dimension(:,:), Intent(in)    :: Lower, Upper
       Real(KIND=rkind),    Allocatable, Dimension(:,:), Intent(in)    :: Data
     End Subroutine Write_MEM_Density
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module mem_density_data_mod
