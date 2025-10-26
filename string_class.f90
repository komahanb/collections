!=====================================================================!
! Contains a derived type 'string' and implemented procedures
!
! Author: Komahan Boopathy (komahan@gatech.edu)
!=====================================================================!

module string_class

  use object_class, only : object, destroy_object

  implicit none

  private
  public :: string

  !-------------------------------------------------------------------!
  ! Derived type for string
  !-------------------------------------------------------------------!

  type, extends(object) :: string

     character(:), allocatable :: str ! character array
     type(integer)             :: count ! length

   contains

     ! Override
     procedure             :: print
     procedure, pass(this) :: destroy => destroy_string
     final                 :: finalize_string

  end type string

  !-------------------------------------------------------------------!
  ! Interface to construct a string
  !-------------------------------------------------------------------!

  interface string
     module procedure create
  end interface string

contains

  !===================================================================!
  ! Construct a string object from the supplied literal, find its
  ! length, initialize its hashcode as zero.
  !===================================================================!

  pure type(string) function create(str) result (this)

    type(character(*)), intent(in) :: str

    ! Copy the literal so the backing buffer persists beyond the caller
    allocate(this % str, source=str)

    this % count = len(str)

  end function create

  !===================================================================!
  ! Destructor for string object
  !===================================================================!

  impure subroutine destroy_string(this)

    class(string), intent(inout) :: this

    ! Invoke base-class cleanup first in case parent state is added later
    call destroy_object(this)
    if (allocated(this % str)) deallocate(this % str)

  end subroutine destroy_string

  impure subroutine finalize_string(this)

    type(string), intent(inout) :: this

    call destroy_string(this)

  end subroutine finalize_string

  !===================================================================!
  ! Returns the string representation of the object
  !===================================================================!

  impure subroutine print(this)

    class(string), intent(in) :: this

    print *, "string : ", this % str

  end subroutine print

end module string_class
