program test_hashtable
  
  use hashtable_class, only : hashtable
  use object_class, only : object
  use string_class, only : string
  
  implicit none

  class(hashtable), allocatable :: htable
  type(integer) :: i
  
  allocate(htable, source = hashtable(10, 1.5d0))
  
  do i = 1, 10
     call htable % set_entry(i, string('ko'))
  end do

  if (htable % count /= 10) then
     error stop "hashtable count mismatch"
  end if

  do i = 1, 10
     block
       class(object), allocatable :: entry
       call htable % get_entry(i, entry)
       if (allocated(entry)) then
          call entry % print()
          call entry % destroy()
          deallocate(entry)
       end if
     end block
  end do

  call htable % print()
  print *, size(htable % table)

  deallocate(htable)
  
end program test_hashtable
