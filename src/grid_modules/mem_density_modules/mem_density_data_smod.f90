Submodule ( mem_density_data_mod ) mem_density_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_N
     If ( N .ge. 1 ) Then
        MEMDD%Data%N = N
     Else
        Error Stop "Abort: mem_density_data%set_N is not greater than or equal to 1"
     End If
  End Procedure set_N
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_N
     N = MEMDD%Data%N
  End Procedure get_N
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_array
     If ( MEMDD%Data%N .ge. 1 ) Then
        If ( Allocated ( l ) ) Deallocate ( l )
        Allocate ( l, mold=MEMDD%Data%lower )
        l = MEMDD%Data%lower
     Else
        Error Stop "Abort: mem_density_data%get_lower_array N is not greater than or equal to 1"
     End If
  End Procedure get_lower_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_element
     If ( Dimen .ge. 1  .and.  Dimen .le. MEMDD%Data%Dimen ) Then
        If ( N .ge. 1  .and.  N .le. MEMDD%Data%N ) Then
           l = MEMDD%Data%lower(Dimen,N)
        Else
           Write (*,'(3(a,i5))') 'Passed N ', N, ' is not between limits: ', 1, ' and ', MEMDD%Data%N
           Error Stop 'mem_density_data_mod%get_lower_element Abort'
        End If
     Else
        Write (*,'(3(a,i5))') 'Passed Dimension ', Dimen, ' is not between limits: ', 1, ' and ', MEMDD%Data%Dimen
        Error Stop 'mem_density_data_mod%get_lower_element Abort'
     End If
  End Procedure get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_array
     If ( MEMDD%Data%N .ge. 1 ) Then
        If ( Allocated ( u ) ) Deallocate ( u )
        Allocate ( u, mold=MEMDD%Data%upper )
        u = MEMDD%Data%upper
     Else
        Error Stop "Abort: mem_density_data%get_upper_array N is not greater than or equal to 1"
     End If
  End Procedure get_upper_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_element
     If ( Dimen .ge. 1  .and.  Dimen .le. MEMDD%Data%Dimen ) Then
        If ( N .ge. 1  .and.  N .le. MEMDD%Data%N ) Then
           u = MEMDD%Data%upper(Dimen,N)
        Else
           Write (*,'(3(a,i5))') 'Passed N ', N, ' is not between limits: ', 1, ' and ', MEMDD%Data%N
           Error Stop 'mem_density_data_mod%get_upper_element Abort'
        End If
     Else
        Write (*,'(3(a,i5))') 'Passed Dimension ', Dimen, ' is not between limits: ', 1, ' and ', MEMDD%Data%Dimen
        Error Stop 'mem_density_data_mod%get_upper_element Abort'
     End If
  End Procedure get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_array
     If ( MEMDD%Data%N .ge. 1 ) Then
        If ( Allocated ( data ) ) Deallocate ( data )
        Allocate ( data, mold=MEMDD%Data%Data )
        data = MEMDD%Data%Data
     Else
        Write (*,'(3(a,i5))') 'Passed N ', MEMDD%Data%N, ' is not between limits: ', 1, ' and ', MEMDD%Data%N
        Error Stop 'mem_density_data_mod%get_data_element Abort'
     End If
  End Procedure get_data_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_array_n
     If ( N .ge. 1  .and.  N .le. MEMDD%Data%N ) Then
        If ( Allocated ( data ) ) Deallocate ( data )
        Allocate ( data(MEMDD%Data%lower(MEMDD%Data%Dimen,N):MEMDD%Data%upper(MEMDD%Data%Dimen,N)), &
    source=MEMDD%Data%Data(MEMDD%Data%lower(MEMDD%Data%Dimen,N):MEMDD%Data%upper(MEMDD%Data%Dimen,N),N) )
     Else
        Write (*,'(3(a,i5))') 'Passed N ', N, ' is not between limits: ', 1, ' and ', MEMDD%Data%N
        Error Stop 'mem_density_data_mod%get_data_array_n Abort'
     End If
  End Procedure get_data_array_n
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_element
     If ( N .ge. 1  .and.  N .le. MEMDD%Data%N ) Then
        If ( Dimen .ge. MEMDD%Data%lower(MEMDD%Data%Dimen,N)  .and.  Dimen .le. MEMDD%Data%upper(MEMDD%Data%Dimen,N) ) Then
           data = MEMDD%Data%Data(Dimen,N)
        Else
           Write (*,'(3(a,i5))') 'Passed Dimension ', Dimen, ' is not between limits: ', MEMDD%Data%lower(MEMDD%Data%Dimen,N), ' and ', MEMDD%Data%upper(MEMDD%Data%Dimen,N)
           Error Stop 'energy_data_mod%get_data_element Abort'
        End If
     Else
           Write (*,'(3(a,i5))') 'Passed N ', N, ' is not between limits: ', 1, ' and ', MEMDD%Data%N
           Error Stop 'mem_density_data_mod%get_data_element Abort'
     End If
  End Procedure get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Read_MEM_Density
!
    Include 'Read_MEM_Density_Data.inc'
!
!****************************************************************************************************
! Take the data out of the target structure and put it into the calling parameters
!   Real_1D_nX_Data: lower(Dimen,N), upper(Dimen,N), Data(minval(lower(Dimen,:)):maxval(upper()),N)
!****************************************************************************************************
!
    Select Type ( Data_up )
       Type is ( Real_1D_nX_Data )
!
          Associate ( D => MEMDD%Data )
!
            D%Dimen = A_t%Dimen
            D%N     = N
!
            If ( Allocated(D%lower) ) Deallocate ( D%lower )
            If ( Allocated(D%upper) ) Deallocate ( D%upper )
            Allocate ( D%lower, mold=A_t%lower )
            Allocate ( D%upper, mold=A_t%upper )
            D%lower = A_t%lower
            D%upper = A_t%upper
!
            If ( Allocated(D%lmin) ) Deallocate ( D%lmin )
            If ( Allocated(D%umax) ) Deallocate ( D%umax )
            Allocate ( D%lmin(D%Dimen) )
            Allocate ( D%umax(D%Dimen) )
            Do i = 1, D%Dimen
               D%lmin(i) = minval(D%lower(i,:))
               D%umax(i) = maxval(D%upper(i,:))
            End Do
!
            If ( Allocated(D%Data) ) Deallocate ( D%Data )
            Allocate ( D%Data, mold=A_t%Data )
            D%Data = A_t%Data
!
          End Associate
!
    End Select
!
    Include 'Deallocate_MEM_Density_Data.inc'
!
  End Procedure Read_MEM_Density
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_MEM_Density
!
    Include 'Write_MEM_Density_Data_1.inc'
!
!****************************************************************************************************
! Allocate and fill the target structure
!   A_t(Real_1D_1X_Data): lower(Dimen,N), upper(Dimen,N), lmin(Dimen), umax(Dimen), Data(Dimen,N)
!****************************************************************************************************
!
    A_t%N = N
!
    If ( Allocated ( A_t%lower ) ) Deallocate ( A_t%lower )
    If ( Allocated ( A_t%upper ) ) Deallocate ( A_t%upper )
    Allocate ( A_t%lower, mold=Lower )
    Allocate ( A_t%upper, mold=Upper )
    A_t%lower = Lower
    A_t%upper = Upper
!
    If ( Allocated ( A_t%lmin ) ) Deallocate ( A_t%lmin )
    If ( Allocated ( A_t%umax ) ) Deallocate ( A_t%umax )
    Allocate ( A_t%lmin(1:A_t%Dimen) )
    Allocate ( A_t%umax(1:A_t%Dimen) )
    Do i = 1, A_t%Dimen
       A_t%lmin(i) = minval ( A_t%lower(i,:) )
       A_t%umax(i) = maxval ( A_t%upper(i,:) )
    End Do
!
    If ( Allocated ( A_t%Data ) ) Deallocate ( A_t%Data )
    Allocate ( A_t%Data, mold=Data )
    A_t%Data = Data
!
    Include 'Write_MEM_Density_Data_2.inc'
    Include 'Deallocate_MEM_Density_Data.inc'
!
  End Procedure Write_MEM_Density
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule mem_density_data_smod
