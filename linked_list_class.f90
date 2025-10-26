!=====================================================================!
! Module containing linked list implementations
!=====================================================================!

module linked_list_class

  use object_class              , only : object, destroy_object
  use abstract_collection_class , only : abstract_collection
  use iterator_interface        , only : iterator

  implicit none

  private

  public :: node, doubly_linked_list, list_iterator

  !-------------------------------------------------------------------!
  ! Node is a special type of object that points to other nodes
  !-------------------------------------------------------------------!

  type, extends(object) :: node

     ! The data can be encapsulated as any object
     class(object), allocatable :: data

     ! Points to the next node
     type(node), pointer :: next => null()

     ! Points to the previous node
     type(node), pointer :: prev => null()

   contains

     procedure             :: print
     procedure, pass(this) :: destroy => destroy_node
     final                 :: finalize_node

  end type node

  ! Publicly visible polymorphic function to create node
  interface node
     module procedure create_node
  end interface node

  !-------------------------------------------------------------------!
  ! Doubly linked list is a specialized object that points to next and
  ! previous nodes
  !-------------------------------------------------------------------!

  type, extends(abstract_collection) :: doubly_linked_list

     type(node), pointer :: head => null()
     type(node), pointer :: tail => null()
     type(integer)       :: length = 0

   contains

     ! Implement procedures deferred in interface
     procedure :: size
     procedure :: get_iterator

     ! Special methods
     procedure             :: append
     procedure, pass(this) :: destroy => destroy_doubly_linked_list
     final                 :: finalize_list

  end type doubly_linked_list

  ! Public function to create doubly linked list
  interface doubly_linked_list
     module procedure create_doubly_linked_list
  end interface doubly_linked_list

  !--------------------------------------------------------------------!
  ! Type that tells whether next node exists and return the node
  !--------------------------------------------------------------------!

  type, extends(iterator) :: list_iterator

     type(node), pointer :: current_node => null()

   contains

     procedure             :: has_next
     procedure             :: next
     procedure, pass(this) :: destroy => destroy_iterator
     final                 :: finalize_iterator

  end type list_iterator

  interface list_iterator
     module procedure create_list_iterator
  end interface list_iterator

contains

  !===================================================================!
  ! Create an iterator to traverse the list and perform operations
  !===================================================================!

  impure type(list_iterator) function create_list_iterator(current_node) &
       & result(this)

    type(node), pointer, intent(in) :: current_node

    if (associated(current_node)) then
       this % current_node => current_node
    else
       nullify(this % current_node)
    end if

  end function create_list_iterator

  !===================================================================!
  ! Constructor for node
  !===================================================================!

  pure type(node) function create_node(data) result(this)

    class(object), intent(in) :: data

    allocate(this % data, source=data)
    nullify(this % next)
    nullify(this % prev)

  end function create_node

    !===================================================================!
  ! Returns the string representation of the object
  !===================================================================!

  impure subroutine print(this)

    class(node), intent(in) :: this

    print *, "node : "
    if (allocated(this % data)) then
       call this % data % print()
    end if

    !xcall this % next % print()

  end subroutine print

  !===================================================================!
  ! Instantiate an empty list
  !===================================================================!

  pure type(doubly_linked_list) function create_doubly_linked_list() &
       & result(this)

    nullify(this % head)
    nullify(this % tail)
    this % length = 0

  end function create_doubly_linked_list

  !===================================================================!
  ! Append the item to list of nodes
  !===================================================================!

  impure subroutine append(this, item)

    class(doubly_linked_list), intent(inout) :: this
    class(object), intent(in) :: item

    type(node), pointer :: new_node

    allocate(new_node, source = node(item))
    nullify(new_node % next)

    if (.not. associated(this % head)) then
       ! First insertion seeds both head and tail pointers
       this % head => new_node
       this % tail => new_node
    else
       ! Splice the node at the tail to preserve append-order semantics
       new_node % prev => this % tail
       this % tail % next => new_node
       this % tail => new_node
    end if

    this % length = this % length + 1

  end subroutine append

  !===================================================================!
  ! Size of the collection
  !===================================================================!

  pure type(integer) function size(this)

    class(doubly_linked_list), intent(in) :: this

    size = this % length

  end function size

  !===================================================================!
  ! Creates a new iterator instance, points it to the head and returns
  !===================================================================!

  impure subroutine get_iterator(this, iter)

    class(doubly_linked_list), intent(in) :: this
    class(iterator), allocatable, intent(out) :: iter

    if (allocated(iter)) deallocate(iter)

    ! Allocate the polymorphic iterator and seed it with the head pointer
    allocate(list_iterator :: iter)
    select type(li => iter)
    type is (list_iterator)
       if (associated(this % head)) then
          li % current_node => this % head
       else
          nullify(li % current_node)
       end if
    end select

  end subroutine get_iterator

  !----------------------------------------------------------------!
  ! Tells if there is a next element in collection
  !----------------------------------------------------------------!

  pure type(logical) function has_next(this)

    class(list_iterator), intent(in) :: this

    has_next = associated(this % current_node)

  end function has_next

  !----------------------------------------------------------------!
  ! Returns the next element in collection
  !----------------------------------------------------------------!

  impure subroutine next(this, next_entry)

    class(list_iterator), intent(inout) :: this
    class(object), allocatable, intent(out) :: next_entry

    if (allocated(next_entry)) deallocate(next_entry)

    if (.not. associated(this % current_node)) return
    if (.not. allocated(this % current_node % data)) then
       this % current_node => this % current_node % next
       return
    end if

    allocate(next_entry, source = this % current_node % data)
    ! Advance down the chain for the next call
    this % current_node => this % current_node % next

  end subroutine next


  !===================================================================!
  ! Destroy the iterator when it goes out of scope
  !===================================================================!

  impure subroutine finalize_iterator(this)

    type(list_iterator), intent(inout) :: this

    call destroy_iterator(this)

  end subroutine finalize_iterator

  impure subroutine destroy_iterator(this)

    class(list_iterator), intent(inout) :: this

    nullify(this % current_node)
    call destroy_object(this)

  end subroutine destroy_iterator

  !===================================================================!
  ! Release all nodes owned by the list
  !===================================================================!

  impure subroutine finalize_list(this)

    type(doubly_linked_list), intent(inout) :: this

    call destroy_doubly_linked_list(this)

  end subroutine finalize_list

  impure subroutine destroy_doubly_linked_list(this)

    class(doubly_linked_list), intent(inout) :: this
    class(node)              , pointer       :: cursor
    class(node)              , pointer       :: next

    cursor => this % head
    do while (associated(cursor))
       next => cursor % next
       ! Destroy each node's payload before releasing the node itself
       call destroy_node(cursor)
       deallocate(cursor)
       cursor => next
    end do

    nullify(this % head)
    nullify(this % tail)
    this % length = 0

    call destroy_object(this)

  end subroutine destroy_doubly_linked_list

  !===================================================================!
  ! Destroy a single node (ensures encap data is released)
  !===================================================================!

  impure subroutine finalize_node(this)

    type(node), intent(inout) :: this

    call destroy_node(this)

  end subroutine finalize_node

  impure subroutine destroy_node(this)

    class(node), intent(inout) :: this

    if (allocated(this % data)) then
       ! Propagate destruction down to the stored element
       call this % data % destroy()
       deallocate(this % data)
    end if

    nullify(this % next)
    nullify(this % prev)

    call destroy_object(this)

  end subroutine destroy_node

end module linked_list_class
