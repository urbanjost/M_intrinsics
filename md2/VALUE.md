In Fortran, the VALUE attribute specifies that an argument passed to a
subprogram (subroutine or function) should use pass-by-value semantics
rather than Fortran’s default pass-by-reference behavior.

Introduced in Fortran 2003, it tells the compiler that the dummy argument
should receive a local copy of the data, isolating the original variable
from any modifications.

    **Local Copy:** The subprogram works on a local, temporary copy of
    the argument.

    **No Side Effects:** You can modify the dummy argument inside the
    subprogram as much as you want; the original variable in the calling
    program remains completely unchanged.

    **"Copy-In" Semantics:** It behaves like a "copy-in" mechanism without a
    "copy-out" upon exit.

### Dual Meanings Depending on Context

The exact mechanical behavior of VALUE depends heavily on whether you
are interacting with C code or writing pure Fortran:

### Context What it actually does and Primary Use Case

 With BIND(C) Places the actual raw value of the data directly onto
 the stack.

 C Interoperability: Crucial for calling standard C functions that expect
 arguments by value.

Without BIND(C) The compiler safely creates a temporary, writable copy
behind the scenes and passes its reference.

Pure Fortran: Safely modifying a passed argument locally without risking
changes to the original.

### Code Example

```fortran
program main
    implicit none
    integer :: x = 10

    call modify_value(x)
    print *, "Value of x in main after call:", x ! Output will still be 10
contains

    subroutine modify_value(num)
        integer, value :: num ! Passed by value

        num = num + 5
        print *, "Value inside subroutine:", num  ! Output will be 15
    end subroutine modify_value
end program main
```

### Contrast with INTENT(IN)

While both INTENT(IN) and VALUE protect the original calling argument
from being mutated, they enforce it differently:


    INTENT(IN): The argument is a reference to the original variable,
    and the compiler forbids you from modifying it inside the routine.

    VALUE: The argument is a separate copy, and you are allowed to
    modify it freely inside the routine (acting like a local variable)
    without altering the caller's data.


An example of how to use the VALUE attribute alongside ISO_C_BINDING to
interface with a C function:
