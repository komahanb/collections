!=====================================================================!
! Support module providing a derived payload type for list tests
!=====================================================================!

module test_measurement_class

  use iso_fortran_env , only : dp => real64
  use object_class    , only : object, destroy_object
  use string_class    , only : string

  implicit none

  private
  public :: measurement, make_measurement, dp

  type, extends(object) :: measurement

     type(string) :: label
     integer      :: count
     real(dp)     :: value

   contains

     procedure :: print
     procedure, pass(this) :: destroy => destroy_measurement
     final     :: finalize_measurement

  end type measurement

  interface measurement
     module procedure make_measurement
  end interface measurement

contains

  pure type(measurement) function make_measurement(label, count, value) &
       & result(this)

    character(*), intent(in) :: label
    integer     , intent(in) :: count
    real(dp)    , intent(in) :: value

    this % label = string(label)
    this % count = count
    this % value = value

  end function make_measurement

  impure subroutine print(this)

    class(measurement), intent(in) :: this

    print *, "measurement : ", this % label % str, this % count, this % value

  end subroutine print

  impure subroutine destroy_measurement(this)

    class(measurement), intent(inout) :: this

    call this % label % destroy()
    call destroy_object(this)

  end subroutine destroy_measurement

  impure subroutine finalize_measurement(this)

    type(measurement), intent(inout) :: this

    call destroy_measurement(this)

  end subroutine finalize_measurement

end module test_measurement_class

!=====================================================================!
! Test program for list
!=====================================================================!

program test_list

  use string_class
  use linked_list_class
  use iterator_interface
  use object_class
  use test_measurement_class, only : measurement, make_measurement, dp

  implicit none

  call exercise_string_list()
  call exercise_measurement_list()

contains

  subroutine exercise_string_list()

    class(doubly_linked_list), allocatable :: list
    class(iterator), allocatable :: it
    class(object), allocatable :: elem
    character(len=32), parameter :: expected(4) = &
         (/ character(len=32) :: 'hello', 'boopathy', &
         'komahan boopathy', 'komahan boopathy' /)
    integer :: i

    allocate(list, source = doubly_linked_list())

    call list % append(string("hello"))
    call list % append(string("boopathy"))
    call list % append(string("komahan boopathy"))
    call list % append(string("komahan boopathy"))

    if (list % size() /= size(expected)) then
       error stop "list size mismatch"
    end if

    call list % get_iterator(it)
    i = 1
    do while (it % has_next())
       call it % next(elem)

        select type(str => elem)
        class is (string)
           if (trim(str % str) /= expected(i)) then
              error stop "iterator yielded unexpected value"
           end if
        class default
           error stop "unexpected element type in list"
        end select

       if (allocated(elem)) deallocate(elem)
       i = i + 1
    end do

    if (i /= size(expected) + 1) then
       error stop "iterator did not traverse entire list"
    end if

    if (allocated(it)) deallocate(it)
    if (allocated(list)) deallocate(list)

  end subroutine exercise_string_list

  subroutine exercise_measurement_list()

    class(doubly_linked_list), allocatable :: list
    class(iterator), allocatable :: it
    class(object), allocatable :: elem
    type(measurement), allocatable :: expected(:)
    integer :: i

    allocate(list, source = doubly_linked_list())
    allocate(expected(3))

    expected(1) = measurement("temperature", 1, 273.15_dp)
    expected(2) = measurement("pressure"   , 2, 101.3_dp)
    expected(3) = measurement("humidity"   , 3, 42.0_dp)

    do i = 1, size(expected)
       call list % append(expected(i))
    end do

    if (list % size() /= size(expected)) then
       error stop "measurement list size mismatch"
    end if

    call list % get_iterator(it)
    i = 1
    do while (it % has_next())
       call it % next(elem)

       select type(rec => elem)
       class is (measurement)
          if (trim(rec % label % str) /= trim(expected(i) % label % str)) then
             error stop "measurement label mismatch"
          end if

          if (rec % count /= expected(i) % count) then
             error stop "measurement count mismatch"
          end if

          if (abs(rec % value - expected(i) % value) > 1.0e-9_dp) then
             error stop "measurement value mismatch"
          end if
       class default
          error stop "unexpected measurement type in list"
       end select

       if (allocated(elem)) deallocate(elem)
       i = i + 1
    end do

    if (i /= size(expected) + 1) then
       error stop "measurement iterator did not traverse entire list"
    end if

    if (allocated(it)) deallocate(it)
    if (allocated(list)) deallocate(list)

    do i = 1, size(expected)
       call expected(i) % destroy()
    end do
    deallocate(expected)

  end subroutine exercise_measurement_list

end program test_list
