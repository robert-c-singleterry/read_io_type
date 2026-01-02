Submodule ( io_type_data_mod ) read_write_basic_smod
!
  Use kind_parameters_mod
  Use parameters_mod
!
  Implicit None
!
!**********************************************************************************************************************************
! This module defines the raw reads/writes of derived data types to/from a data file.  The access can be ASCII or Binary with the default being Binary.
!     This module contains 1D through 7D routines but can define array data types to 15D, the 2008 Standard (Intel allows 31D, PGI is unknown).
!     This module can handle any derived data type to be read/written to a file.  Just add the derived data type and a corresponding Read_<type> and Write_<type>
!     subrotuine to the module.  Make it provate and it cannot be intercepted by any other routine Use'ing this module
!**********************************************************************************************************************************
!
Contains
!
!==================================================================================================================================
!==================================================================================================================================
! Read Data
!==================================================================================================================================
!==================================================================================================================================
!
  Module Procedure Read_Data
!
!**********************************************************************************************************************************
! This routine reads data into the data type passed by Data_up and passes it back to the calling routine.
!       The data type is queried below and the proper set of reads are used.
!       Any data type can be read with this routine.
!**********************************************************************************************************************************
!
!**********************************************************************************************************************************
! Local variables
!   i - do loop index
!   LU - The Logical Unit number to read
!   IOSTAT - Message buffer from IO errors
!   IOMSG - Message buffer from memory managment errors
!   RW - Flag to determine if reading or writting to Output_Bytes
!**********************************************************************************************************************************
!
    Integer(KIND=ikind)       :: i, LU, IOSTAT
    Character(LEN=IOMSG_SIZE) :: IOMSG
    Logical                   :: RW = .true.
!
!**********************************************************************************************************************************
! Open the data file for read either formatted/sequential or unformatted/stream
!**********************************************************************************************************************************
!
BO: If ( IOTD%Binary ) Then
       Open ( newunit=LU, file=trim(FILE), status='old', form='unformatted', access='stream',     action='read', iostat=IOSTAT, iomsg=IOMSG )
    Else
       Open ( newunit=LU, file=trim(FILE), status='old', form='formatted',   access='sequential', action='read', iostat=IOSTAT, iomsg=IOMSG )
    End If BO
!
OPerr:If ( IOSTAT .ne. 0_ikind ) Then
       Write (*,'(a,i0,1x,a)') 'File Open Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Read_Data'
    End If OPerr
!
!**********************************************************************************************************************************
! Select code execution on the data type being read
!**********************************************************************************************************************************
!
DUPtyp:Select Type ( Data_up )
!
!**********************************************************************************************************************************
! Type: Char_1D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Char_1D_1X_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'c', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Char_1D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Char_1D_nX_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'c', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_1D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_1D_1X_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_1D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_1D_nX_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_2D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_2D_1X_Data )

          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_2D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_2D_nX_Data )

          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_3D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_3D_1X_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_3D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_3D_nX_Data )

          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_4D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_4D_1X_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_4D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_4D_nX_Data )

          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_5D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_5D_1X_Data )
!
          Call IOTD%Read_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_5D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_5D_nX_Data )

          Call IOTD%Read_Specific_Data ( LU, Data_up, N )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type RadICal - read data
!**********************************************************************************************************************************
!
!       Type is ( RadICal )
!
!          Call IOTD%Read_RadICal_Data ( LU, Data_up )
!Qradical: If ( .not. IOTD%Quite ) then
!             Write (*,*) 'Read ', trim(FILE), ' - no size data available'
!          End If Qradical
!
!**********************************************************************************************************************************
! Class Default - Error out
!**********************************************************************************************************************************
!
       Class Default
!
          Write (*,'(a,i0,1x,a)') 'The class of the data passed to Read_Data was not recognized'
          Stop 'Abort Read_Data'
!
!**********************************************************************************************************************************
! End Select Type on Data_up
!**********************************************************************************************************************************
!
    End Select DUPTyp
!
!**********************************************************************************************************************************
! Close the Data File
!**********************************************************************************************************************************
!
    Close ( unit=LU, iostat=IOSTAT, iomsg=IOMSG )
CLerr:If ( IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'File Close Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Read_Data'
    End If CLerr
!
!**********************************************************************************************************************************
! End of Subroutine Read_Data
!**********************************************************************************************************************************
!
  End Procedure Read_Data
!
!==================================================================================================================================
!==================================================================================================================================
! Write_Data
!==================================================================================================================================
!==================================================================================================================================
!
  Module Procedure Write_Data
!
!**********************************************************************************************************************************
! This routine writes data from the data type passed by Data_up to a file
!       The data type is queried below and the proper set of writes are used.
!       Any data type can be written with this routine.
!**********************************************************************************************************************************
!
!**********************************************************************************************************************************
! Local variables
!   i - do loop index
!   LU - The Logical Unit number for write
!   IOSTAT - Message buffer from IO errors
!   IOMSG - Message buffer from memory managment errors
!   RW - Flag to determine if reading or writting to Output_Bytes
!**********************************************************************************************************************************
!
    Integer(KIND=ikind)       :: i, LU, IOSTAT
    Character(LEN=IOMSG_SIZE) :: IOMSG
    Logical                   :: RW = .false.
!
!**********************************************************************************************************************************
! Open the data file for write
!**********************************************************************************************************************************
!
OB: If ( IOTD%Binary ) Then
       Open ( newunit=LU, file=trim(FILE), status='replace', form='unformatted', access='stream',     action='write', iostat=IOSTAT, iomsg=IOMSG )
    Else
       Open ( newunit=LU, file=trim(FILE), status='replace', form='formatted',   access='sequential', action='write', iostat=IOSTAT, iomsg=IOMSG )
    End If OB
!
OPerr:If ( IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'File Open Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Write_Data'
    End If OPerr
!
!**********************************************************************************************************************************
! Select code execution on the data type being written
!**********************************************************************************************************************************
!
DUPtyp:Select Type ( Data_up )
!
!**********************************************************************************************************************************
! Type: Char_1D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Char_1D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'c', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Char_1D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Char_1D_nX_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'c', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_1D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_1D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_1D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_1D_nX_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_2D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_2D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_2D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_2D_nX_Data )

          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_3D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_3D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_3D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_3D_nX_Data )

          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_4D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_4D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_4D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_4D_nX_Data )

          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_5D_1X_Data
!**********************************************************************************************************************************
!
       Type is ( Real_5D_1X_Data )
!
          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes ( RW, FILE, 'r', Data_up%Dimen, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type: Real_5D_nX_Data
!**********************************************************************************************************************************
!
       Type is ( Real_5D_nX_Data )

          Call IOTD%Write_Specific_Data ( LU, Data_up )
          Call IOTD%Output_Bytes_nX ( RW, FILE, 'r', Data_up%Dimen, Data_up%N, Data_up%lower, Data_up%upper )
!
!**********************************************************************************************************************************
! Type RadICal - write data
!**********************************************************************************************************************************
!
!       Type is ( RadICal )
!
!          Call IOTD%Write_RadICal_Data ( LU, Data_up )
!Qradical: If ( .not. IOTD%Quite ) Then
!             Write (*,*) 'Wrote ', trim(FILE), ' - no size data available'
!          End If Qradical
!
!**********************************************************************************************************************************
! Class Default - Error out
!**********************************************************************************************************************************
!
       Class Default
!
          Write (*,'(a,i0,1x,a)') 'The class of the data passed to Write_Data was not recognized'
          Stop 'Abort Write_Data'
!
!**********************************************************************************************************************************
! End Select Type on Data_up
!**********************************************************************************************************************************
!
    End Select DUPTyp
!
!**********************************************************************************************************************************
! Close the Data File
!**********************************************************************************************************************************
!
    Close ( unit=LU, iostat=IOSTAT, iomsg=IOMSG )
CLerr:If ( IOSTAT .ne. 0 ) Then
       Write (*,'(a,i0,1x,a)') 'File Close Error, IOSTAT = ', IOSTAT, trim(IOMSG)
       Stop 'Abort Write_Data'
    End If CLerr
!
!**********************************************************************************************************************************
! End of Subroutine Write_Data
!**********************************************************************************************************************************
!
  End Procedure Write_Data
!
!==================================================================================================================================
!==================================================================================================================================
! Routine to write out the number of Bytes read/written for types with single arrays
!==================================================================================================================================
!==================================================================================================================================
!
  Module Procedure Output_Bytes
!
!**********************************************************************************************************************************
! Local Varaibles
!   Data_size - The size in B/kB/MB/GB/TB of the data
!   unit - The unit used in the write statement
!   punit - The possible sizes allowed
!   i - Do loop index
!**********************************************************************************************************************************
!
    Integer(KIND=ikind)      :: i, Data_Size, convert, lf
    Real(KIND=rkind)         :: rtemp
    Character(LEN=2)         :: unit, punit(5) = [ 'B ', 'kB', 'MB', 'GB', 'TB' ]
!
    Integer(KIND=ikind)      :: itest
    Real(KIND=rkind)         :: rtest
    Character(LEN=CLEN_SIZE) :: ctest
!
!**********************************************************************************************************************************
! Determine the size in Bytes of a binary data file
!**********************************************************************************************************************************
!
Bin:If ( IOTD%Binary ) Then
!
! Find the total number of elements
       Data_size = 1_ikind
Bsize: Do i = 1, Dimen
          Data_size = Data_size * ( upper(i)-lower(i)+1_ikind )
       End Do Bsize
!
! Convert to bytes
       If      ( Type .eq. 'i' ) Then
          Data_size = Data_size * storage_size(itest) / 8_ikind
       Else If ( Type .eq. 'r' ) Then
          Data_size = Data_size * storage_size(rtest) / 8_ikind
       Else If ( Type .eq. 'c' ) Then
          Data_size = Data_size * storage_size(ctest) / 8_ikind
       End If
!
! Add the number of bounds bytes
       Data_size = Data_size + ( 2_ikind * Dimen * storage_size(itest) / 8_ikind )
!
!**********************************************************************************************************************************
! Determine the size in Bytes of an ASCII data file
!**********************************************************************************************************************************
!
    Else
!
! Find the total number of elements
       Data_size = 1_ikind
Asize: Do i = 1, Dimen
          Data_size = Data_size * ( upper(i)-lower(i)+1_ikind )
       End Do Asize
       lf = Data_Size / 5_ikind + 1_ikind
!
! Convert to Bytes
       If      ( Type .eq. 'i' ) Then
          Data_size = Data_size * ASCII_BOUND_SIZE
       Else If ( Type .eq. 'r' ) Then
          Data_size = Data_size * ASCII_DATA_SIZE
       Else If ( Type .eq. 'c' ) Then
          Data_size = Data_size * CLEN_SIZE
       End If
!
! Add the number of bounds bytes
       Data_size = Data_size + ( 2_ikind * Dimen * ASCII_BOUND_SIZE )
!
! Add the number of <lf>
       Data_size = Data_size + lf
!
!**********************************************************************************************************************************
! End of IF block on data size determination
!**********************************************************************************************************************************
!
    End If Bin
!
!**********************************************************************************************************************************
! Find the 1024 byte scale that brings the size between >=1 and <1024 then set unit to the two letter code for the scale factor
!**********************************************************************************************************************************
!
    unit = 'ER'
    convert = 1_ikind
    rtemp = real(Data_size)
unt:Do i = 1, 5
       If ( rtemp .ge. 1.0_rkind  .and.  rtemp .lt. 1024.0_rkind ) Then
          unit = punit(i)
          Exit
       End If
       convert = convert * 1024_ikind
       rtemp = rtemp / 1024.0_rkind
    End Do unt
!
!**********************************************************************************************************************************
! Tell the user - whether a read or write
!**********************************************************************************************************************************
!
RDF:If ( Read_flag ) Then
       If ( .not. IOTD%Quite ) Write (*,'(1x,f14.7,1x,a2,a,a)') real(Data_size)/real(convert), unit, ' read from ', trim(FILE)
    Else
       If ( .not. IOTD%Quite ) Write (*,'(1x,f14.7,1x,a2,a,a)') real(Data_size)/real(convert), unit, ' written to ', trim(FILE)
    End If RDF
!
!**********************************************************************************************************************************
! End of function Output_Bytes
!**********************************************************************************************************************************
!
  End Procedure Output_Bytes
!
!==================================================================================================================================
!==================================================================================================================================
! Routine to write out the number of Bytes read/written for types with multiple arrays
!==================================================================================================================================
!==================================================================================================================================
!
  Module Procedure Output_Bytes_nX
!
!**********************************************************************************************************************************
! Local Varaibles
!   Data_size - The size in B/kB/MB/GB/TB of the data
!   unit - The unit used in the write statement
!   punit - The possible sizes allowed
!   i - Do loop index
!**********************************************************************************************************************************
!
    Integer(KIND=ikind)      :: i, j, temp, Data_Size, convert, lf, lmin, umax
    Real(KIND=rkind)         :: rtemp
    Character(LEN=2)         :: unit, punit(5) = [ 'B ', 'kB', 'MB', 'GB', 'TB' ]
!
    Integer(KIND=ikind)      :: itest
    Real(KIND=rkind)         :: rtest
    Character(LEN=CLEN_SIZE) :: ctest
!
!**********************************************************************************************************************************
! Determine the size in Bytes of a binary data file
!**********************************************************************************************************************************
!
Bin:If ( IOTD%Binary ) Then
!
! Find the total number of elements
       Data_size = 0_ikind
BsizeN:Do j = 1, N
          temp = 1_ikind
BsizeD:   Do i = 1, Dimen
             temp = temp * ( upper(i,j)-lower(i,j)+1_ikind )
          End Do BsizeD
          Data_size = Data_size + temp
       End Do BsizeN
!
! Convert to bytes
       If      ( Type .eq. 'i' ) Then
          Data_size = Data_size * storage_size(itest) / 8_ikind
       Else If ( Type .eq. 'r' ) Then
          Data_size = Data_size * storage_size(rtest) / 8_ikind
       Else If ( Type .eq. 'c' ) Then
          Data_size = Data_size * storage_size(ctest) / 8_ikind
       End If
!
! Add the number of bounds bytes
       Data_size = Data_size + ( 2_ikind * Dimen * N * storage_size(itest) / 8_ikind )
!
!**********************************************************************************************************************************
! Determine the size in Bytes of an ASCII data file
!**********************************************************************************************************************************
!
    Else
!
! Find the total number of elements
       Data_size = 0_ikind
AsizeN:Do j = 1, N
          temp = 1_ikind
Asize:    Do i = 1, Dimen
             temp = temp * ( upper(i,j)-lower(i,j)+1_ikind )
          End Do Asize
          Data_size = Data_size + temp
       End Do AsizeN
       lf = Data_size / 5_ikind + 1_ikind + N
!
! Convert to Bytes
       If      ( Type .eq. 'i' ) Then
          Data_size = Data_size * ASCII_BOUND_SIZE
       Else If ( Type .eq. 'r' ) Then
          Data_size = Data_size * ASCII_DATA_SIZE
       Else If ( Type .eq. 'c' ) Then
          Data_size = Data_size * CLEN_SIZE
       End If
!
! Add the number of bounds bytes
       Data_size = Data_size + ( 2_ikind * Dimen * N * ASCII_BOUND_SIZE )
!
! Add the number of <lf>
       Data_size = Data_size + lf
!
!**********************************************************************************************************************************
! End of IF block on data size determination
!**********************************************************************************************************************************
!
    End If Bin
!
!**********************************************************************************************************************************
! Find the 1024 byte scale that brings the size between >=1 and <1024 then set unit to the two letter code for the scale factor
!**********************************************************************************************************************************
!
    unit = 'ER'
    convert = 1_ikind
    rtemp = real(Data_size)
unt:Do i = 1, 5
       If ( rtemp .ge. 1.0_rkind  .and.  rtemp .lt. 1024.0_rkind ) Then
          unit = punit(i)
          Exit
       End If
       convert = convert * 1024_ikind
       rtemp = rtemp / 1024.0_rkind
    End Do unt
!
!**********************************************************************************************************************************
! Tell the user - whether a read or write
!**********************************************************************************************************************************
!
RDF:If ( Read_flag ) Then
       If ( .not. IOTD%Quite ) Write (*,'(1x,f14.7,1x,a2,a,a)') real(Data_size)/real(convert), unit, ' read from ', trim(FILE)
    Else
       If ( .not. IOTD%Quite ) Write (*,'(1x,f14.7,1x,a2,a,a)') real(Data_size)/real(convert), unit, ' written to ', trim(FILE)
    End If RDF
!
!**********************************************************************************************************************************
! End of function Output_Bytes
!**********************************************************************************************************************************
!
  End Procedure Output_Bytes_nX
!
End Submodule read_write_basic_smod
