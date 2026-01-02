Module io_type_data_mod
!
  Use kind_parameters_mod
  Use parameters_mod
!
  Implicit None
!
  Private
  Public :: IO_Type_Data
!
  Public :: Char_1D_1X_Data
  Public :: Char_1D_nX_Data
!
  Public :: Real_1D_1X_Data
  Public :: Real_1D_nX_Data
!
  Public :: Real_2D_1X_Data
  Public :: Real_2D_nX_Data
!
  Public :: Real_3D_1X_Data
  Public :: Real_3D_nX_Data
!
  Public :: Real_4D_1X_Data
  Public :: Real_4D_nX_Data
!
  Public :: Real_5D_1X_Data
  Public :: Real_5D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type IO_Type_Data
     Private
     Logical :: Quite, Binary
  Contains
!
    Procedure, Public  :: set_Binary, set_Quite
    Procedure, Public  :: get_Binary, get_Quite
    Procedure, Public  :: Read_Data,  Write_Data
!
    Procedure, Private :: Output_Bytes
    Procedure, Private :: Output_Bytes_nX
!
    Procedure, Private ::                        Read_Char_1D_1X,  Read_Real_1D_1X,  Read_Real_2D_1X,  Read_Real_3D_1X,  Read_Real_4D_1X,  Read_Real_5D_1X
    Procedure, Private ::                        Read_Char_1D_nX,  Read_Real_1D_nX,  Read_Real_2D_nX,  Read_Real_3D_nX,  Read_Real_4D_nX,  Read_Real_5D_nX
    Generic,   Private :: Read_Specific_Data  => Read_Char_1D_1X,  Read_Real_1D_1X,  Read_Real_2D_1X,  Read_Real_3D_1X,  Read_Real_4D_1X,  Read_Real_5D_1X, &
                                                 Read_Char_1D_nX,  Read_Real_1D_nX,  Read_Real_2D_nX,  Read_Real_3D_nX,  Read_Real_4D_nX,  Read_Real_5D_nX
!
    Procedure, Private ::                        Write_Char_1D_1X, Write_Real_1D_1X, Write_Real_2D_1X, Write_Real_3D_1X, Write_Real_4D_1X, Write_Real_5D_1X
    Procedure, Private ::                        Write_Char_1D_nX, Write_Real_1D_nX, Write_Real_2D_nX, Write_Real_3D_nX, Write_Real_4D_nX, Write_Real_5D_nX
    Generic,   Private :: Write_Specific_Data => Write_Char_1D_1X, Write_Real_1D_1X, Write_Real_2D_1X, Write_Real_3D_1X, Write_Real_4D_1X, Write_Real_5D_1X, &
                                                 Write_Char_1D_nX, Write_Real_1D_nX, Write_Real_2D_nX, Write_Real_3D_nX, Write_Real_4D_nX, Write_Real_5D_nX
!
  End Type IO_Type_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 1
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen):upper(Dimen))
!
  Type Char_1D_1X_Data
     Integer(KIND=ikind)                                 :: Dimen = 1
     Integer(KIND=ikind),      Allocatable ,Dimension(:) :: lower, upper
     Character(LEN=CLEN_SIZE), Allocatable ,Dimension(:) :: Data
  End Type Char_1D_1X_Data
!
! Dimen = 1
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen):umax(Dimen),1:N)
!
  Type Char_1D_nX_Data
     Integer(KIND=ikind)                                   :: Dimen = 1
     Integer(KIND=ikind)                                   :: N     = 0
     Integer(KIND=ikind),      Allocatable, Dimension(:)   :: lmin, umax
     Integer(KIND=ikind),      Allocatable, Dimension(:,:) :: lower, upper
     Character(LEN=CLEN_SIZE), Allocatable, Dimension(:,:) :: Data
  End Type Char_1D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 1
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen):upper(Dimen))
!
  Type Real_1D_1X_Data
     Integer(KIND=ikind)                            :: Dimen = 1
     Integer(KIND=ikind), Allocatable ,Dimension(:) :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:) :: Data
  End Type Real_1D_1X_Data
!
! Dimen = 1
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen):umax(Dimen),1:N)
!
  Type Real_1D_nX_Data
     Integer(KIND=ikind)                              :: Dimen = 1
     Integer(KIND=ikind)                              :: N     = 0
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: lmin, umax
     Integer(KIND=ikind), Allocatable ,Dimension(:,:) :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:) :: Data
  End Type Real_1D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 2
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen-1):upper(Dimen-1),
!      lower(Dimen-0):upper(Dimen-0))
!
  Type Real_2D_1X_Data
     Integer(KIND=ikind)                              :: Dimen = 2
     Integer(KIND=ikind), Allocatable ,Dimension(:)   :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:) :: Data
  End Type Real_2D_1X_Data
!
! Dimen = 2
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen-1):umax(Dimen-1),
!      lmin(Dimen-0):umax(Dimen-0),1:N)
!
  Type Real_2D_nX_Data
     Integer(KIND=ikind)                                :: Dimen = 2
     Integer(KIND=ikind)                                :: N     = 0
     Integer(KIND=ikind), Allocatable, Dimension(:)     :: lmin, umax
     Integer(KIND=ikind), Allocatable ,Dimension(:,:)   :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:) :: Data
  End Type Real_2D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 3
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen-2):upper(Dimen-2),
!      lower(Dimen-1):upper(Dimen-1),
!      lower(Dimen-0):upper(Dimen-0))
!
  Type Real_3D_1X_Data
     Integer(KIND=ikind)                                :: Dimen = 3
     Integer(KIND=ikind), Allocatable ,Dimension(:)     :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:) :: Data
  End Type Real_3D_1X_Data
!
! Dimen = 3
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen-2):umax(Dimen-2),
!      lmin(Dimen-1):umax(Dimen-1),
!      lmin(Dimen-0):umax(Dimen-0),1:N)
!
  Type Real_3D_nX_Data
     Integer(KIND=ikind)                                  :: Dimen = 3
     Integer(KIND=ikind)                                  :: N     = 0
     Integer(KIND=ikind), Allocatable, Dimension(:)       :: lmin, umax
     Integer(KIND=ikind), Allocatable ,Dimension(:,:)     :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:,:) :: Data
  End Type Real_3D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 4
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen-3):upper(Dimen-3),
!      lower(Dimen-2):upper(Dimen-2),
!      lower(Dimen-1):upper(Dimen-1),
!      lower(Dimen-0):upper(Dimen-0))
!
  Type Real_4D_1X_Data
     Integer(KIND=ikind)                                  :: Dimen = 4
     Integer(KIND=ikind), Allocatable ,Dimension(:)       :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:,:) :: Data
  End Type Real_4D_1X_Data
!
! Dimen = 4
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen-3):umax(Dimen-3),
!      lmin(Dimen-2):umax(Dimen-2),
!      lmin(Dimen-1):umax(Dimen-1),
!      lmin(Dimen-0):umax(Dimen-0),1:N)
!
  Type Real_4D_nX_Data
     Integer(KIND=ikind)                                    :: Dimen = 4
     Integer(KIND=ikind)                                    :: N     = 0
     Integer(KIND=ikind), Allocatable, Dimension(:)         :: lmin, umax
     Integer(KIND=ikind), Allocatable ,Dimension(:,:)       :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:,:,:) :: Data
  End Type Real_4D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Dimen = 5
! lower(Dimen)
! upper(Dimen)
! data(lower(Dimen-4):upper(Dimen-4),
!      lower(Dimen-3):upper(Dimen-3),
!      lower(Dimen-2):upper(Dimen-2),
!      lower(Dimen-1):upper(Dimen-1),
!      lower(Dimen-0):upper(Dimen-0))
!
  Type Real_5D_1X_Data
     Integer(KIND=ikind)                                    :: Dimen = 5
     Integer(KIND=ikind), Allocatable ,Dimension(:)         :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:,:,:) :: Data
  End Type Real_5D_1X_Data
!
! Dimen = 5
! lower(Dimen,N)
! upper(Dimen,N)
! lmin(Dimen) = minval(lower(Dimen,:))
! umax(Dimen) = maxval(upper(Dimen,:))
! data(lmin(Dimen-4):umax(Dimen-4),
!      lmin(Dimen-3):umax(Dimen-3),
!      lmin(Dimen-2):umax(Dimen-2),
!      lmin(Dimen-1):umax(Dimen-1),
!      lmin(Dimen-0):umax(Dimen-0),1:N)
!
  Type Real_5D_nX_Data
     Integer(KIND=ikind)                                      :: Dimen = 5
     Integer(KIND=ikind)                                      :: N     = 0
     Integer(KIND=ikind), Allocatable, Dimension(:)           :: lmin, umax
     Integer(KIND=ikind), Allocatable ,Dimension(:,:)         :: lower, upper
     Real(KIND=rkind),    Allocatable ,Dimension(:,:,:,:,:,:) :: Data
  End Type Real_5D_nX_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_Binary ( IOTD, Binary )
       Implicit None
       Class ( IO_Type_Data ), Intent(inout) :: IOTD
       Logical,                Intent(in)    :: Binary
     End Subroutine set_Binary
!
     Module Subroutine set_Quite ( IOTD, Quite )
       Implicit None
       Class ( IO_Type_Data ), Intent(inout) :: IOTD
       Logical,                Intent(in)    :: Quite
     End Subroutine set_Quite
!
     Module Function get_Binary ( IOTD ) Result ( Binary )
       Implicit None
       Class ( IO_Type_Data ), Intent(inout) :: IOTD
       Logical                               :: Binary
     End Function get_Binary
!
     Module Function get_Quite ( IOTD ) Result ( Quite )
       Implicit None
       Class ( IO_Type_Data ), Intent(inout) :: IOTD
       Logical                               :: Quite
     End Function get_Quite
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
!
     Module Subroutine Read_Data ( IOTD, FILE, Data_up, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Character(LEN=*),              Intent(in)    :: FILE
       Class ( * ),         Pointer,  Intent(inout) :: Data_up
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Data
!
     Module Subroutine Write_Data ( IOTD, FILE, Data_up )
       Implicit None
       Class ( IO_Type_Data ), Intent(inout) :: IOTD
       Character(LEN=*),       Intent(in)    :: FILE
       Class ( * ), Pointer,   Intent(inout) :: Data_up
     End Subroutine Write_Data
!
     Module Subroutine Output_Bytes ( IOTD, Read_flag, FILE, Type, Dimen, lower, upper  )
       Implicit None
       Class ( IO_Type_Data ),            Intent(inout) :: IOTD
       Logical,                           Intent(in)    :: Read_Flag
       Character(LEN=*),                  Intent(in)    :: FILE
       Character(LEN=1),                  Intent(in)    :: Type
       Integer(KIND=ikind),               Intent(in)    :: Dimen
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: lower, upper
     End Subroutine Output_Bytes
!
     Module Subroutine Output_Bytes_nX ( IOTD, Read_flag, FILE, Type, Dimen, N, lower, upper  )
       Implicit None
       Class ( IO_Type_Data ),              Intent(inout) :: IOTD
       Logical,                             Intent(in)    :: Read_Flag
       Character(LEN=*),                    Intent(in)    :: FILE
       Character(LEN=1),                    Intent(in)    :: Type
       Integer(KIND=ikind),                 Intent(in)    :: Dimen, N
       Integer(KIND=ikind), Dimension(:,:), Intent(in)    :: lower, upper
     End Subroutine Output_Bytes_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Char_1D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Char_1D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Char_1D_1X
!
     Module Subroutine Write_Char_1D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Char_1D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Char_1D_1X
!
     Module Subroutine Read_Char_1D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Char_1D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Char_1D_nX
!
     Module Subroutine Write_Char_1D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Char_1D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Char_1D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Real_1D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_1D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Real_1D_1X
!
     Module Subroutine Write_Real_1D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_1D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_1D_1X
!
     Module Subroutine Read_Real_1D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Real_1D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Real_1D_nX
!
     Module Subroutine Write_Real_1D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_1D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_1D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Real_2D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_2D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Real_2D_1X
!
     Module Subroutine Write_Real_2D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_2D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_2D_1X
!
     Module Subroutine Read_Real_2D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Real_2D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Real_2D_nX
!
     Module Subroutine Write_Real_2D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_2D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_2D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Real_3D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_3D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Real_3D_1X
!
     Module Subroutine Write_Real_3D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_3D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_3D_1X
!
     Module Subroutine Read_Real_3D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Real_3D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Real_3D_nX
!
     Module Subroutine Write_Real_3D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_3D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_3D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Real_4D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_4D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Real_4D_1X
!
     Module Subroutine Write_Real_4D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_4D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_4D_1X
!
     Module Subroutine Read_Real_4D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Real_4D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Real_4D_nX
!
     Module Subroutine Write_Real_4D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_4D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_4D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Read_Real_5D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_5D_1X_Data ), Intent(inout) :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Read_Real_5D_1X
!
     Module Subroutine Write_Real_5D_1X ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_5D_1X_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_5D_1X
!
     Module Subroutine Read_Real_5D_nX ( IOTD, LU, D, N )
       Implicit None
       Class ( IO_Type_Data ),        Intent(inout) :: IOTD
       Type  ( Real_5D_nX_Data ),     Intent(inout) :: D
       Integer(KIND=ikind),           Intent(in)    :: LU
       Integer(KIND=ikind), Optional, Intent(in)    :: N
     End Subroutine Read_Real_5D_nX
!
     Module Subroutine Write_Real_5D_nX ( IOTD, LU, D )
       Implicit None
       Class ( IO_Type_Data ),    Intent(inout) :: IOTD
       Type  ( Real_5D_nX_Data ), Intent(in)    :: D
       Integer(KIND=ikind),       Intent(in)    :: LU
     End Subroutine Write_Real_5D_nX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module io_type_data_mod
