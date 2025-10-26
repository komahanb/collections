!=====================================================================!
! The base abstract implementation for collection of objects as sets,
! lists. The deferred procedures are to be implemented by specialized
! collection classes.
! 
! Author: Komahan Boopathy (komahan@gatech.edu)
!=====================================================================!

module abstract_collection_class

  use collection_interface , only : collection
  use iterator_interface   , only : iterator
  use object_class         , only : object  
 
  implicit none

  private
  public :: abstract_collection

  type, abstract, extends(collection) :: abstract_collection

   contains

     procedure :: contains
     procedure :: is_empty    

  end type abstract_collection
  
contains

  !===================================================================!
  ! Returns .true. if the abstract_collection is empty
  !===================================================================!

  pure type(logical) function is_empty(this)
    
    class(abstract_collection), intent(in) :: this
    
    is_empty = this % size() .eq. 0
    
  end function is_empty

  !===================================================================!
  ! Returns .true. if the abstract_collection contains the 'element'
  !===================================================================!
  
  impure type(logical) function contains(this, element)

    class(abstract_collection) , intent(in)  :: this
    class(object)              , intent(in)  :: element
    class(iterator)            , allocatable :: it
    class(object)              , allocatable :: candidate
    logical :: found

    ! Obtain the iterator
    call this % get_iterator(it)

    found = .false.

    if (loc(element) .eq. 0) then

       check_null_obj: do while(it % has_next())

          call it % next(candidate)

          ! If the iterator reports an unallocated entry, we found null
          if (.not. allocated(candidate)) then
             found = .true.
             exit check_null_obj
          end if

          call candidate % destroy()
          deallocate(candidate)

       end do check_null_obj

       print *, "NULL element encountered!!!"

    else

       check_not_null: do while(it % has_next())

          call it % next(candidate)
          if (.not. allocated(candidate)) cycle

          if (element % equals(candidate)) then
             found = .true.
             exit check_not_null
          end if

          call candidate % destroy()
          deallocate(candidate)

       end do check_not_null

    end if

    if (allocated(candidate)) then
       call candidate % destroy()
       deallocate(candidate)
    end if

    contains = found

    if (allocated(it)) then
       call it % destroy()
       deallocate(it)
    end if

  end function contains

end module abstract_collection_class
