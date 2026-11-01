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
