Submodule ( mem_densprof_data_mod ) mem_densprof_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_array
     l = MEMDPD%Data%lower(MEMDPD%Data%Dimen)
  End Procedure get_lower_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_lower_element
     If ( ind .ge. 1  .and.  ind .le. MEMDPD%Data%Dimen ) Then
        l = MEMDPD%Data%lower(ind)
     Else
        Write (*,'(3(a,i5))') 'get_lower_element: Passed index ', ind, ' is not between limits: ', 1, ' and ', MEMDPD%Data%Dimen
        Error Stop 'mem_densprof_data_mod%get_lower_element Abort'
     End if
  End Procedure get_lower_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_array
     u = MEMDPD%Data%upper(MEMDPD%Data%Dimen)
  End Procedure get_upper_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_upper_element
     If ( ind .ge. 1  .and.  ind .le. MEMDPD%Data%Dimen ) Then
        u = MEMDPD%Data%upper(ind)
     Else
        Write (*,'(3(a,i5))') 'get_upper_element: Passed index ', ind, ' is not between limits: ', 1, ' and ', MEMDPD%Data%Dimen
        Error Stop 'mem_densprof_data_mod%get_upper_element Abort'
     End if
  End Procedure get_upper_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_array
     If ( Allocated ( data ) ) Deallocate ( data )
     Allocate ( data(MEMDPD%Data%lower(MEMDPD%Data%Dimen):MEMDPD%Data%upper(MEMDPD%Data%Dimen)), source = MEMDPD%Data%Data )
  End Procedure get_data_array
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_data_element
     If ( ind .ge. lbound(MEMDPD%Data%Data,Dim=MEMDPD%Data%Dimen)  .and.  ind .le. ubound(MEMDPD%Data%Data,Dim=MEMDPD%Data%Dimen) ) Then
        data = MEMDPD%Data%Data(ind)
     Else
        Write (*,'(3(a,i5))') 'get_upper_element: Passed index ', ind, ' is not between limits: ', lbound(MEMDPD%Data%Data,Dim=MEMDPD%Data%Dimen), &
                                                                                          ' and ', ubound(MEMDPD%Data%Data,Dim=MEMDPD%Data%Dimen)
        Error Stop 'mem_densprof_data_mod%get_data_element Abort'
     End If
  End Procedure get_data_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Read_MEM_Densprof
!
    Include 'Read_MEM_Densprof_Data.inc'
!
!****************************************************************************************************
! Take the data out of the target structure and put it into the calling parameters
!   Char_1D_1X_Data: lower(:), upper(:), Data(:)
!****************************************************************************************************
!
    Select Type ( Data_up )
       Type is ( Char_1D_1X_Data )
!
          Associate ( D => MEMDPD%Data )
!
            D%Dimen = A_t%Dimen
!
            If ( Allocated(D%lower) ) Deallocate ( D%lower )
            If ( Allocated(D%upper) ) Deallocate ( D%upper )
            Allocate ( D%lower, mold=A_t%lower )
            Allocate ( D%upper, mold=A_t%upper )
            D%lower = A_t%lower
            D%upper = A_t%upper
!
            If ( Allocated(D%Data) ) Deallocate ( D%Data )
            Allocate ( D%Data, mold=A_t%Data )
            D%Data = A_t%Data
!
          End Associate
!
    End Select
!
    Include 'Deallocate_MEM_Densprof_Data.inc'
!
  End Procedure Read_MEM_Densprof
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_MEM_Densprof
!
    Include 'Write_MEM_Densprof_Data_1.inc'
!
!****************************************************************************************************
! Allocate and fill the target structure
!   A_t(Char_1D_1X_Data): lower(:), upper(:), Data(:)
!****************************************************************************************************
!
    If ( Allocated ( A_t%lower ) ) Deallocate ( A_t%lower )
    If ( Allocated ( A_t%upper ) ) Deallocate ( A_t%upper )
    Allocate ( A_t%lower(A_t%Dimen) )
    Allocate ( A_t%upper(A_t%Dimen) )
    Do i = 1, A_t%Dimen
       A_t%lower(i) = lbound(Data,Dim=i)
       A_t%upper(i) = ubound(Data,Dim=i)
    End Do
!
    If ( Allocated ( A_t%Data ) ) Deallocate ( A_t%Data )
    Allocate ( A_t%Data, mold=Data )
    A_t%Data = Data
!
    Include 'Write_MEM_Densprof_Data_2.inc'
    Include 'Deallocate_MEM_Densprof_Data.inc'
!
  End Procedure Write_MEM_Densprof
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule mem_densprof_data_smod
