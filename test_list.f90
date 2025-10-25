!=====================================================================!
! Test program for list
!=====================================================================!

program test_list

  use string_class
  use linked_list_class
  use iterator_interface
  use object_class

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

  allocate(it, source = list % get_iterator())
  i = 1
  do while (it % has_next())
     allocate(elem, source = it % next())

     select type(str => elem)
     class is (string)
        if (trim(str % str) /= expected(i)) then
           error stop "iterator yielded unexpected value"
        end if
     class default
        error stop "unexpected element type in list"
     end select

     deallocate(elem)
     i = i + 1
  end do

  if (i /= size(expected) + 1) then
     error stop "iterator did not traverse entire list"
  end if

  deallocate(it)
  deallocate(list)
  
end program test_list
