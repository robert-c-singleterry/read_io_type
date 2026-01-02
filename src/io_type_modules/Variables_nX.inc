! Variables_nX.inc
!**********************************************************************************************************************************
! Local Varaibles
!   IOSTAT - THe status of he IO statement
!   IOMSG - The associate message with an error in the IO statement
!   i,j - do loop variable
!**********************************************************************************************************************************
!
    Integer(KIND=ikind)                     :: IOSTAT, i, j, ind
    Integer(KIND=ikind), Dimension(D%Dimen) :: l, u
    Character(LEN=IOMSG_SIZE)               :: IOMSG
