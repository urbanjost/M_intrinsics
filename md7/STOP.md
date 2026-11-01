## stop

### **Name**

**stop**(7) - \[STATEMENT\] initiates termination of execution

### **Synopsis**
```fortran
stop [ stop-code ]
```
```fortran
error stop [ stop-code ]
```

### **Characteristics**

- **stop-code** is a constant scalar _character_or _integer_ expression,
  of default kind.

### **Description**

A *STOP* statement will cause the program to terminate normally.

It may provide additional information in the form of output or a system
status code, depending on the system.

Any messages generated appear on the ERROR\_UNIT file, as identified in
the intrinsic module ISO\_FORTRAN\_ENV. This unit is often referred to
as "stderr".

It is recommended that systems write the value of the stop code whether
numeric or a string.

Note that although *STOP* causes a "normal" termination,  system status
codes or "exit codes" are often used for error processing in many
scripting languages. This code may be detectable by
**EXECUTE\_SYSTEM\_COMMAND**(3).

Execution of an **ERROR STOP** statement initiates error termination
*of* an execution, which on several systems includes the output from a
traceback.

So when an image is terminated by a **STOP** or **ERROR STOP** statement,
its stop code, if any, is made available in a processor-dependent manner.

If any exception is signaling on a stopped image, the processor issues
a warning indicating which exceptions are signaling;

When normal termination occurs on more than one image, it is expected
that a processor-dependent summary of any stop codes and signaling
exceptions will *be* made available.

If an integer **stop-code** is used as the process exit status, the
processor might be able to interpret only values within a limited
range, **or** only a limited portion of the integer value (for
example, only the least-significant 8 bits).

If the **stop-code** is of type character or does not appear,
**or** if an END PROGRAM statement is executed, it is recommended
that the value zero be supplied as the process exit status, if the
processor supports that concept.

### **Examples**

Sample:

```fortran
program demo_stop
! select which STOP call to make from command line
use, intrinsic :: iso_fortran_env, only : stderr=>ERROR_UNIT
implicit none
integer                      :: stopcode, i
character(len=:),allocatable :: which, message
character(len=*),parameter   :: types(*)=[character(len=20) :: &
   'basic',  &
   'text', &
   'zero', &
   'nonzero', &
   'variable', &
   'expression', &
   'error', &
   'errornum', &
   'errorstring']

   which=get_arg(1)
   !if(which=='')which='all'

   select case(which)
      ! normal terminations:
      ! A STOP with no non-zero numeric parameter is a normal
      ! termination and generally returns a zero status value if the
      ! system supports return statuses
    case('basic'); stop    ! usually displays nothing
    case('zero');  stop 0  ! sometimes displays "STOP 0" or "0"
    case('text');  stop 'That is all, folks!'
      !
      ! All other stops are generally used to indicate an error or
      ! special exit type
    case('nonzero');               stop 10
    case('variable'); stopcode=11;   stop stopcode
    case('expression'); stopcode=11; stop 110/stopcode
    case('string'); message='oops';  stop 'ERROR:['//message//']'
      ! Error terminations:
      ! ERROR STOP is always an error stop, even without a stop-code
      ! ERROR STOP often displays a traceback but that is not required
    case('error')
      error stop
    case('errornum')
      stopcode=10
      error stop stopcode+3
    case('errorstring')
      message='That is all, folks!'
      error stop 'ERROR:'//message
    case('all')
      which=get_arg(0)
      do i=1,size(types)
         write(*,*)which//' '//types(i)
         call cmd(which//' '//types(i))
      enddo
    case default
      if(which.eq.'')then
         write(*,'(a)')'enter a stop type on command line.'
      else
         write(*,'(a)')'unknown selection '//which
      endif
      write(*,'(*(a,1x))')&
      &'types are',(trim(types(i)),i=1,size(types)),'or "all"'
   end select
contains

   elemental impure subroutine cmd(command)
      ! a functional interface for calling system commands
      use, intrinsic :: iso_fortran_env, only : &
      & stderr=>ERROR_UNIT, stdout=>OUTPUT_UNIT
      character(len=*),intent(in) :: command
      logical                    :: wait
      integer                    :: exitstat
      integer                    :: cmdstat
      character(len=256)         :: cmdmsg
      wait=.false.
      exitstat=0
      cmdstat=0
      call execute_command_line(command=command,wait=wait, &
      & exitstat=exitstat,cmdstat=cmdstat,cmdmsg=cmdmsg)
      if(cmdstat.ne.0)then
         flush(stdout)
         write(stderr,'(a)')trim(cmdmsg)
         flush(stderr)
      endif
      if(exitstat.ne.0)then
         flush(stdout)
         write(stderr,'(*(g0))')'exitstat=',exitstat,':',trim(command)
         flush(stderr)
      endif
      !cmd=merge(.true.,.false.,exitstat==0)
   end subroutine cmd

   function get_arg(n,status) result(arg)
      integer,intent(in)          :: n
      integer,intent(out),optional :: status
      integer                     :: argument_length, istat
      character(len=:),allocatable :: arg
      !
      ! allocate string big enough to hold command line argument
      !
      call get_command_argument( number=n, length=argument_length )
      if(allocated(arg))deallocate( arg )
      allocate(character(len=argument_length) :: arg )
      call get_command_argument(n, arg, status=istat )
      if(present(status)) status=istat
   end function get_arg

end program demo_stop
```
### **Standard**

   FORTRAN 77, ERROR STOP introduced in Fortran f2018

 _Fortran statement descriptions (license: MIT) \@urbanjost_
