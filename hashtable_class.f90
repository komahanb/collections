!=====================================================================!
! 
!=====================================================================!

! http://grepcode.com/file/repository.grepcode.com/java/root/jdk/openjdk/6-b14/java/util/Hashtable.java#Hashtable
module hashtable_class

  use iso_fortran_env, only : dp => REAL64
  use object_class, only : object, destroy_object

  implicit none

  type :: slot
     class(object), allocatable :: value
  end type slot

  private
  public :: hashtable
  private :: slot

  type, extends(object) :: hashtable

     type(slot), allocatable :: table(:) ! table of values
     integer  :: count       = 0            ! number of keys stored
     integer  :: threshold   = 0            ! threshold for rehashing
     real(dp) :: load_factor = 1.0_dp       ! factor to increase the size
     integer  :: mod_count   = 0            ! number of rehashings happened

   contains

     procedure :: print
     procedure :: set_entry
     procedure :: get_entry
     procedure, pass(this) :: destroy => destroy_hashtable
     final     :: finalize_hashtable
      
  end type hashtable

  ! Constructor
  interface hashtable
     module procedure create_hashtable
  end interface hashtable

contains
  
  impure type(hashtable) function create_hashtable(initial_capacity, load_factor) &
       & result(this)

    integer  , intent(in) :: initial_capacity
    real(dp) , intent(in) :: load_factor    
    integer :: capacity

    ! Sanity check in the initial capacity of hashtable
    if (initial_capacity .le. 0) then
       print *, "Invalid initial capacity", initial_capacity
       stop
    end if

    ! Sanity check on the load factor
    if (load_factor .le. 0 .or. load_factor .ne. load_factor) then
       print *, "Invalid load factor", load_factor
       stop
    end if

    capacity = initial_capacity

    this % load_factor = load_factor
    ! Threshold governs when a resize/rehash should be triggered
    this % threshold   = max(1, int(capacity*load_factor))
    this % count       = 0
    this % mod_count   = 0

    allocate(this % table(capacity))

  end function create_hashtable

  impure subroutine print(this)
    
    class(hashtable), intent(in) :: this
    
    integer :: bucket_count

    if (allocated(this % table)) then
       bucket_count = size(this % table)
    else
       bucket_count = 0
    end if
    
    print *, "hashtable@    ", this % hashcode()
    print *, " buckets:     ", bucket_count
    print *, " count:       ", this % count
    print *, " threshold:   ", this % threshold
    print *, " load_factor: ", this % load_factor
    print *, " mod_count:   ", this % mod_count

  end subroutine print

  impure subroutine set_entry(this, position, item)

    class(hashtable), intent(inout) :: this
    integer          , intent(in)   :: position
    class(object)    , intent(in)   :: item
    integer :: capacity
    logical :: was_occupied

    if (.not. allocated(this % table)) then
       error stop "hashtable is not initialized"
    end if

    capacity = size(this % table)
    if (position < 1 .or. position > capacity) then
      error stop "position out of bounds"
    end if

    was_occupied = allocated(this % table(position) % value)
    if (was_occupied) deallocate(this % table(position) % value)

    ! Store a copy so callers can safely reuse their object
    allocate(this % table(position) % value, source = item)

    if (.not. was_occupied) then
       this % count = this % count + 1
    end if

  end subroutine set_entry

  impure subroutine get_entry(this, position, entry)

    class(hashtable), intent(in) :: this
    integer          , intent(in) :: position
    class(object)    , allocatable, intent(out) :: entry
    integer :: capacity

    if (allocated(entry)) deallocate(entry)

    if (.not. allocated(this % table)) return

    capacity = size(this % table)
    if (position < 1 .or. position > capacity) return

    if (.not. allocated(this % table(position) % value)) return

    ! Provide a defensive copy so callers cannot mutate internal storage
    allocate(entry, source = this % table(position) % value)

  end subroutine get_entry
  
  impure subroutine finalize_hashtable(this)

    type(hashtable), intent(inout) :: this

    call destroy_hashtable(this)

  end subroutine finalize_hashtable

  impure subroutine destroy_hashtable(this)

    class(hashtable), intent(inout) :: this
    integer :: slot_index

    if (allocated(this % table)) then
       do slot_index = 1, size(this % table)
          if (allocated(this % table(slot_index) % value)) then
             ! Delegate cleanup to stored objects before releasing slots
             call this % table(slot_index) % value % destroy()
             deallocate(this % table(slot_index) % value)
          end if
       end do
       deallocate(this % table)
    end if

    this % count       = 0
    this % threshold   = 0
    this % mod_count   = 0
    this % load_factor = 1.0_dp

    call destroy_object(this)

  end subroutine destroy_hashtable
  
end module hashtable_class
