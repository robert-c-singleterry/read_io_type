Module mem_densprof_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
  Use io_type_data_mod, only : IO_Type_Data, Char_1D_1X_Data
!
  Implicit None
!
  Private
  Public :: MEM_Densprof_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type MEM_Densprof_Data
     Private
     Type ( Char_1D_1X_Data ), Private :: Data
  Contains
     Procedure, Private ::                 get_lower_array,  get_lower_element
     Generic,   Public  :: get_lower    => get_lower_array,  get_lower_element
     Procedure, Private ::                 get_upper_array,  get_upper_element
     Generic,   Public  :: get_upper    => get_upper_array,  get_upper_element
     Procedure, Private ::                 get_data_array,   get_data_element
     Generic,   Public  :: get_data     => get_data_array,   get_data_element
     Procedure, Public  :: Read_MEM_Densprof
     Procedure, Public  :: Write_MEM_Densprof
  End Type MEM_Densprof_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_lower_array ( MEMDPD, l )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Integer(KIND=ikind),         Intent(out)   :: l
     End Subroutine get_lower_array
!
     Module Subroutine get_lower_element ( MEMDPD, ind, l )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Integer(KIND=ikind),         Intent(in)    :: ind
       Integer(KIND=ikind),         Intent(out)   :: l
     End Subroutine get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_upper_array ( MEMDPD, u )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Integer(KIND=ikind),         Intent(out)   :: u
     End Subroutine get_upper_array
!
     Module Subroutine get_upper_element ( MEMDPD, ind, u )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Integer(KIND=ikind),         Intent(in)    :: ind
       Integer(KIND=ikind),         Intent(out)   :: u
     End Subroutine get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine get_data_array ( MEMDPD, data )
       Implicit None
       Class ( MEM_Densprof_Data ),                         Intent(inout) :: MEMDPD
       Character(LEN=CLEN_SIZE), Allocatable, Dimension(:), Intent(out)   :: data
     End Subroutine get_data_array
!
     Module Subroutine get_data_element ( MEMDPD, ind, data )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Integer(KIND=ikind),         Intent(in)    :: ind
       Character(LEN=CLEN_SIZE),    Intent(out)   :: data
     End Subroutine get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_MEM_Densprof ( MEMDPD, IOTD, FILE )
       Implicit None
       Class ( MEM_Densprof_Data ), Intent(inout) :: MEMDPD
       Type ( IO_Type_Data ),       Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),    Intent(in)    :: FILE
     End Subroutine Read_MEM_Densprof
!
     Module Subroutine Write_MEM_Densprof ( MEMDPD, IOTD, FILE, Data )
       Implicit None
       Class ( MEM_Densprof_Data ),                         Intent(inout) :: MEMDPD
       Type ( IO_Type_Data ),                               Intent(inout) :: IOTD
       Character(LEN=CLEN_SIZE),                            Intent(in)    :: FILE
       Character(LEN=CLEN_SIZE), Allocatable, Dimension(:), Intent(in)    :: Data
     End Subroutine Write_MEM_Densprof
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module mem_densprof_data_mod
