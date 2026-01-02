Module parameters_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
!
!****************************************************************************************************
! Characters: Define the output format of all ASCII data written to a file.
! Integers: Defines the data used to calculate sizes of read/write file
!****************************************************************************************************
!
!                                                         12345678901234567
  Character(Len=17),   Parameter :: DATA_FORMAT_SIZE   = '(:,5(1x,1pe14.7))'
  Integer(KIND=ikind), Parameter :: ASCII_DATA_SIZE    =       1 +   14
!
!                                                         123456789012
  Character(Len=03),   Parameter :: TDATA_FORMAT_SIZE  = '(a)'
  Character(Len=12),   Parameter :: CDATA_FORMAT_SIZE  = '(:,10(a,1x))'
!
!                                                         1234567890123
  Character(Len=13),   Parameter :: BOUND_FORMAT_SIZE  = '(:,10(1x,i7))'
  Integer(KIND=ikind), Parameter :: ASCII_BOUND_SIZE   =        1 + 7
!
!                                                         1234567890
  Character(Len=10),   Parameter :: SBOUND_FORMAT_SIZE = '(:,10(i7))'
!
!****************************************************************************************************
! Define the length of all string sizes
!****************************************************************************************************
!
  Integer(KIND=ikind), Parameter :: CLEN_SIZE  = 1024
  Integer(KIND=ikind), Parameter :: IOMSG_SIZE = 120
!
!****************************************************************************************************
! Data for default file format
!       For Binary file formats: G_BINARY = .true.
!       For ASCII file formats:  G_BINARY = .false.
! Default value is ASCII input/output - change to .true. to be Binary input/output
!****************************************************************************************************
!
  Logical,             Parameter :: G_BINARY = .false.
!
End Module parameters_mod
