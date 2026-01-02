Module type_radical_mod
!
  Use Parameters_Mod
!
  Implicit None
!
  Private
!
  Public :: Read_RadICal, Write_RadICal
  Public :: RadICal
!
  Type RadICal
     Integer                                       :: maxmat, maxray, dimen=3
     Integer          ,Allocatable ,Dimension(:)   :: materials
     Real             ,Allocatable ,Dimension(:)   :: origin
     Integer          ,Allocatable ,Dimension(:,:) :: matnum
     Real             ,Allocatable ,Dimension(:,:) :: thick, rays
  End Type RadICal
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  Called by Read_Write_Basic_Mod.f90
!
  Subroutine Read_RadICal ( LU, Binary, D )
!
!**********************************************************************************************************************************
! This subroutine is for the RadICal derived type data read
!**********************************************************************************************************************************
!
    Implicit None
!
!**********************************************************************************************************************************
! LU - The logical unit for input
! Binary - Flag for binary or ASCII input
! D - The data to pass back and is of type RadICal
!**********************************************************************************************************************************
!
    Integer          ,Intent(in)  :: LU
    Logical          ,Intent(in)  :: Binary
    Type ( RadICal ) ,Intent(out) :: D
!
!**********************************************************************************************************************************
! Local Varaibles
!   IOSTAT - THe status of he IO statement
!   IOMSG - The associate message with an error in the IO statement
!   i - do loop variable
!   rdum - dummy real variable
!   mat - the number of mats per ray
!   iray - index over rays
!**********************************************************************************************************************************
!
    Integer                       :: IOSTAT, i, mat, iray
    Real                          :: rdum
    Character(LEN=IOMSG_SIZE)     :: IOMSG
!
!**********************************************************************************************************************************
! Make sure that materials is not allocated
!**********************************************************************************************************************************
!
DMAlc1:If ( Allocated ( D%materials ) ) Then
       Write (*,'(a)') 'Materials already allocated, deallocate'
       Deallocate ( D%materials )
    End If DMAlc1
!
!**********************************************************************************************************************************
! Make sure that matnum is not allocated
!**********************************************************************************************************************************
!
DMAlc2:If ( Allocated ( D%matnum ) ) Then
       Write (*,'(a)') 'Matnum already allocated, deallocate'
       Deallocate ( D%matnum )
    End If DMAlc2
!
!**********************************************************************************************************************************
! Make sure that thick is not allocated
!**********************************************************************************************************************************
!
DMAlc3:If ( Allocated ( D%thick ) ) Then
       Write (*,'(a)') 'Thick already allocated, deallocate'
       Deallocate ( D%thick )
    End If DMAlc3
!
!**********************************************************************************************************************************
! Make sure that origin is not allocated
!**********************************************************************************************************************************
!
DMAlc4:If ( Allocated ( D%origin ) ) Then
       Write (*,'(a)') 'Origin already allocated, deallocate'
       Deallocate ( D%origin )
    End If DMAlc4
!
!**********************************************************************************************************************************
! Make sure that rays is not allocated
!**********************************************************************************************************************************
!
DMAlc5:If ( Allocated ( D%rays ) ) Then
       Write (*,'(a)') 'Rays already allocated, deallocate'
       Deallocate ( D%rays )
    End If DMAlc5
!
!**********************************************************************************************************************************
! Read through the RadICal file to determine maxmat and maxray
!**********************************************************************************************************************************
!
    D%maxmat = -1
    D%maxray =  0
!
! Read through the first three lines
line3:Do i = 1, 3
bin1:  If ( Binary ) Then
          Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG )
       Else
          Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG )
       End If bin1
R1err: If (IOSTAT .ne. 0 ) Then
          Write (*,'(a,i0,1x,a)') 'Pre-read 1 Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
          Stop 'Abort Read_RadICal'
       End If R1err
    End Do line3
!
! Loop forewver
for1:Do
!
! Read the material number
bin2:  If ( Binary ) Then
          Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG, end=100 ) rdum, rdum, rdum, mat
       Else
          Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG, end=100 ) rdum, rdum, rdum, mat
       End If bin2
R2err: If (IOSTAT .ne. 0 ) Then
          Write (*,'(a,i0,1x,a)') 'Pre-read 2 Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
          Stop 'Abort Read_RadICal'
       End If R2err
!
! Increment maxray
       D%maxray = D%maxray + 1
!
! Read the next mat number of lines
Domat: Do i = 1, mat
!
bin3:     If ( Binary ) Then
             Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG )
          Else
             Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG )
          End If bin3
R3err:    If (IOSTAT .ne. 0 ) Then
             Write (*,'(a,i0,1x,a)') 'Pre-read 3 Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
             Stop 'Abort Read_RadICal'
          End If R3err
!
! If mat is larger than maxmat, then save mat in maxmat
          If ( mat .gt. D%maxmat ) D%maxmat = mat
!
! End of loop over mat
       End Do Domat
!
! End Forever loop
    End Do for1
!
!**********************************************************************************************************************************
! Exit pre-read
!**********************************************************************************************************************************
!
100 Continue
!
!**********************************************************************************************************************************
! Allocate Arrays
!**********************************************************************************************************************************
!
    Allocate ( D%materials(D%maxray), D%matnum(D%maxmat,D%maxray), D%rays(D%dimen,D%maxray), D%thick(D%maxmat,D%maxray), d%origin(D%dimen) )
    D%thick = 0.0d0
!
!**********************************************************************************************************************************
! Rewind the file
!**********************************************************************************************************************************
!
    Rewind ( LU )
!
!**********************************************************************************************************************************
! Read the first 2 lines
!**********************************************************************************************************************************
!
line2:Do i = 1, 2
bin4:  If ( Binary ) Then
          Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG )
       Else
          Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG )
       End If bin4
R4err: If (IOSTAT .ne. 0 ) Then
          Write (*,'(a,i0,1x,a)') 'First 2 lines Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
          Stop 'Abort Read_RadICal'
       End If R4err
    End Do line2
!
!**********************************************************************************************************************************
! Read the origin data
!**********************************************************************************************************************************
!
bin5:If ( Binary ) Then
       Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG ) ( D%origin(i), i=1,D%dimen )
    Else
       Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG ) ( D%origin(i), i=1,D%dimen )
    End If bin5
R5err:If (IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'Origin Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Read_RadICal'
    End If R5err
!
!**********************************************************************************************************************************
! Loop over the number of rays
!**********************************************************************************************************************************
!
rays:Do iray = 1, D%maxray
!
!**********************************************************************************************************************************
! Read the ray data and the number of matrerials in that ray
!**********************************************************************************************************************************
!
bin6:  If ( Binary ) Then
          Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG ) ( D%rays(i,iray), i=1,D%dimen ), D%materials(iray)
       Else
          Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG ) ( D%rays(i,iray), i=1,D%dimen ), D%materials(iray)
       End If bin6
R6err: If (IOSTAT .ne. 0 ) Then
          Write (*,'(a,i0,1x,a)') 'Rays and Number of Materials Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
          Stop 'Abort Read_RadICal'
       End If R6err
!
!**********************************************************************************************************************************
! Read the material number and thickness for the ray
!**********************************************************************************************************************************
!
Domats:Do mat = 1, D%materials(iray)
bin7:     If ( Binary ) Then
             Read ( unit=LU,        iostat=IOSTAT, iomsg=IOMSG ) D%matnum(mat,iray), D%thick(mat,iray) 
          Else
             Read ( unit=LU, fmt=*, iostat=IOSTAT, iomsg=IOMSG ) D%matnum(mat,iray), D%thick(mat,iray)
          End If bin7
R7err:    If (IOSTAT .ne. 0 ) Then
             Write (*,'(a,i0,1x,a)') 'Materials and Thickness Read Error, IOSTAT = ', IOSTAT, trim(IOMSG)
             Stop 'Abort Read_RadICal'
          End If R7err
       End Do Domats
!
!**********************************************************************************************************************************
! End of loop over rays
!**********************************************************************************************************************************
!
    End Do rays
!
!**********************************************************************************************************************************
! End of Subroutine
!**********************************************************************************************************************************
!
  End Subroutine Read_RadICal
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  Called by Read_Write_Basic_Mod.f90
!
  Subroutine Write_RadICal ( LU, Binary, D )
!
!**********************************************************************************************************************************
! This subroutine is for the RadICal derived type data read
!**********************************************************************************************************************************
!
    Implicit None
!
!**********************************************************************************************************************************
! LU - The logical unit for input
! Binary - Flag for binary or ASCII input
! D - The data to pass back and is of type RadICal
!**********************************************************************************************************************************
!
    Integer          ,Intent(in) :: LU
    Logical          ,Intent(in) :: Binary
    Type ( RadICal ) ,Intent(in) :: D
!
!**********************************************************************************************************************************
! Local Varaibles
!   IOSTAT - THe status of he IO statement
!   IOMSG - The associate message with an error in the IO statement
!   i - Do loop variable
!   iray - Do loop variable for rays
!   imat - Do loop variable for materials
!**********************************************************************************************************************************
!
    Integer                      :: IOSTAT, i, iray, imat
    Character(LEN=IOMSG_SIZE)    :: IOMSG
!
!**********************************************************************************************************************************
! Write Title and unknown line
!**********************************************************************************************************************************
!
Title:If ( Binary ) Then
       Write ( unit=LU,            iostat=IOSTAT, iomsg=IOMSG ) 'RadICal Thickness File 1.0'
       Write ( unit=LU,            iostat=IOSTAT, iomsg=IOMSG ) ' 0 0'
    Else
       Write ( unit=LU, fmt='(a)', iostat=IOSTAT, iomsg=IOMSG ) 'RadICal Thickness File 1.0'
       Write ( unit=LU, fmt='(a)', iostat=IOSTAT, iomsg=IOMSG ) ' 0 0'
    End If Title
Werr1:If (IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'Title Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Write_RadICal'
    End If Werr1
!
!**********************************************************************************************************************************
! Write origin data
!**********************************************************************************************************************************
!
orig:If ( Binary ) Then
       Write ( unit=LU,                       iostat=IOSTAT, iomsg=IOMSG ) ( D%origin(i), i=1,D%dimen )
    Else
       Write ( unit=LU, fmt=DATA_FORMAT_SIZE, iostat=IOSTAT, iomsg=IOMSG ) ( D%origin(i), i=1,D%dimen )
    End If orig
Werr2:If (IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'Origin Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Write_RadICal'
    End If Werr2
!
!**********************************************************************************************************************************
! Loop over rays
!**********************************************************************************************************************************
!
Dorays:Do iray = 1, D%maxray
!
!**********************************************************************************************************************************
! Write the ray data and the number of materials
!**********************************************************************************************************************************
!
Wrays: If ( Binary ) Then
          Write ( unit=LU,                                 iostat=IOSTAT, iomsg=IOMSG ) ( D%rays(i,iray), i=1,D%dimen ), D%materials(iray)
       Else
          Write ( unit=LU, fmt='(3(1x,1pe26.16),1x,i5.5)', iostat=IOSTAT, iomsg=IOMSG ) ( D%rays(i,iray), i=1,D%dimen ), D%materials(iray)
       End If Wrays
Werr3: If (IOSTAT .ne. 0 ) Then
          Write (*,'(a,i0,1x,a)') 'Ray and Materials Number Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
          Stop 'Abort Write_RadICal'
       End If Werr3
!
!**********************************************************************************************************************************
! Loop over the number of materials in the ray
!**********************************************************************************************************************************
!
Domats:Do imat = 1, D%materials(iray)
!
!**********************************************************************************************************************************
! Write the material number and the thickness
!**********************************************************************************************************************************
!
Wmats:    If ( Binary ) Then
             Write ( unit=LU,                              iostat=IOSTAT, iomsg=IOMSG ) D%matnum(imat,iray), D%thick(imat,iray)
          Else
             Write ( unit=LU, fmt='(1x,i5.5,1x,1pe26.16)', iostat=IOSTAT, iomsg=IOMSG ) D%matnum(imat,iray), D%thick(imat,iray)
          End If Wmats
Werr4:    If (IOSTAT .ne. 0 ) Then
             Write (*,'(a,i0,1x,a)') 'Materials Number and Thickness Write Error, IOSTAT = ', IOSTAT, trim(IOMSG)
             Stop 'Abort Write_RadICal'
          End If Werr4
!
!**********************************************************************************************************************************
! End of loop over the number of materials in the ray
!**********************************************************************************************************************************
!
       End Do Domats
!
!**********************************************************************************************************************************
! End of loop over rays
!**********************************************************************************************************************************
!
    End Do Dorays
!
!**********************************************************************************************************************************
! End for Write_RadICal
!**********************************************************************************************************************************
!
  End Subroutine Write_RadICal
!
End Module type_radical_mod
