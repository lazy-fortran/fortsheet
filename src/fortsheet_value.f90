module fortsheet_value
    !! A cell's value as spreadsheets know it: empty, a number, a text, a
    !! truth value or an error (#DIV/0!, #VALUE!, #REF!, #NAME?, #N/A,
    !! #NUM!, #NULL!), with the conversions between them that formulas use.
    use iso_fortran_env, only: dp => real64
    implicit none
    private

    integer, parameter, public :: V_EMPTY = 0, V_NUMBER = 1, V_TEXT = 2, V_BOOL = 3, V_ERROR = 4

    type, public :: value_t
        integer :: kind = V_EMPTY
        real(dp) :: num = 0.0_dp
        logical :: bool = .false.
        ! a text, or an error's code
        character(len=:), allocatable :: text
    end type value_t

    public :: number_value, text_value, bool_value, error_value, empty_value
    public :: to_number, to_text, to_bool, is_error, general_text, compare_values, reads_as_number
    public :: dp

contains

    pure function number_value(x) result(v)
        real(dp), intent(in) :: x
        type(value_t) :: v
        v%kind = V_NUMBER
        v%num = x
    end function number_value

    pure function text_value(s) result(v)
        character(*), intent(in) :: s
        type(value_t) :: v
        v%kind = V_TEXT
        v%text = s
    end function text_value

    pure function bool_value(b) result(v)
        logical, intent(in) :: b
        type(value_t) :: v
        v%kind = V_BOOL
        v%bool = b
    end function bool_value

    pure function error_value(code) result(v)
        character(*), intent(in) :: code
        type(value_t) :: v
        v%kind = V_ERROR
        v%text = code
    end function error_value

    pure function empty_value() result(v)
        type(value_t) :: v
        v%kind = V_EMPTY
    end function empty_value

    pure logical function is_error(v)
        type(value_t), intent(in) :: v
        is_error = v%kind == V_ERROR
    end function is_error

    subroutine to_number(v, x, err)
        !! v as a number for arithmetic: empty 0, TRUE 1, a text that reads
        !! as a number that number; `err` the error otherwise ("" none).
        type(value_t), intent(in) :: v
        real(dp), intent(out) :: x
        character(len=:), allocatable, intent(out) :: err
        integer :: ios
        x = 0.0_dp
        err = ""
        select case (v%kind)
        case (V_NUMBER)
            x = v%num
        case (V_BOOL)
            x = merge(1.0_dp, 0.0_dp, v%bool)
        case (V_TEXT)
            if (len_trim(v%text) == 0) then
                err = "#VALUE!"
                return
            end if
            if (.not. reads_as_number(v%text, x)) then
                err = "#VALUE!"
            end if
        case (V_ERROR)
            err = v%text
        end select
        ios = 0
    end subroutine to_number

    logical function reads_as_number(s, x)
        !! Whether s is a plain number (sign, digits, a point, an exponent,
        !! a trailing percent), and its value.
        character(*), intent(in) :: s
        real(dp), intent(out) :: x
        character(len=:), allocatable :: t
        integer :: ios, k
        logical :: pct
        t = trim(adjustl(s))
        x = 0.0_dp
        reads_as_number = .false.
        if (len(t) == 0) return
        pct = t(len(t):) == "%"
        if (pct) t = t(:len(t) - 1)
        if (len(t) == 0) return
        if (verify(t, "0123456789+-.eE") /= 0) return
        if (scan(t, "0123456789") == 0) return
        do k = 2, len(t)
            if ((t(k:k) == "+" .or. t(k:k) == "-") .and. t(k - 1:k - 1) /= "e" .and. t(k - 1:k - 1) /= "E") return
        end do
        read (t, *, iostat=ios) x
        if (ios /= 0) return
        if (pct) x = x / 100.0_dp
        reads_as_number = .true.
    end function reads_as_number

    function to_text(v) result(s)
        !! v as text for joining: numbers in the general format, TRUE, FALSE.
        type(value_t), intent(in) :: v
        character(len=:), allocatable :: s
        select case (v%kind)
        case (V_NUMBER)
            s = general_text(v%num)
        case (V_TEXT, V_ERROR)
            s = v%text
        case (V_BOOL)
            s = merge("TRUE ", "FALSE", v%bool)
            s = trim(s)
        case default
            s = ""
        end select
    end function to_text

    subroutine to_bool(v, b, err)
        !! v as a truth value: numbers not 0, TRUE and FALSE as texts.
        type(value_t), intent(in) :: v
        logical, intent(out) :: b
        character(len=:), allocatable, intent(out) :: err
        err = ""
        b = .false.
        select case (v%kind)
        case (V_NUMBER)
            b = v%num /= 0.0_dp
        case (V_BOOL)
            b = v%bool
        case (V_TEXT)
            select case (upper(v%text))
            case ("TRUE"); b = .true.
            case ("FALSE"); b = .false.
            case default; err = "#VALUE!"
            end select
        case (V_ERROR)
            err = v%text
        end select
    end subroutine to_bool

    function general_text(x) result(s)
        !! A number as spreadsheets show it in the general format: at most 15
        !! significant digits, no trailing zeros, an exponent only for very
        !! large or small magnitudes.
        real(dp), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=40) :: t
        integer :: e, k
        real(dp) :: a
        if (x == 0.0_dp) then
            s = "0"
            return
        end if
        a = abs(x)
        if (a >= 1.0e15_dp .or. a < 1.0e-9_dp) then
            write (t, '(es22.14e3)') x
            s = trim(adjustl(t))
            e = index(s, "E")
            k = e - 1
            do while (k > 1)
                if (s(k:k) /= "0") exit
                k = k - 1
            end do
            if (s(k:k) == ".") k = k - 1
            s = s(:k) // "E" // exponent_text(s(e + 1:))
            return
        end if
        if (a == aint(a) .and. a < 1.0e15_dp) then
            write (t, '(i0)') nint(x, kind=8)
            s = trim(t)
            return
        end if
        e = floor(log10(a))
        write (t, '(f40.' // itoa(max(0, min(30, 14 - e))) // ')') x
        s = trim(adjustl(t))
        if (index(s, ".") > 0) then
            k = len(s)
            do while (s(k:k) == "0")
                k = k - 1
            end do
            if (s(k:k) == ".") k = k - 1
            s = s(:k)
        end if
        if (s(1:1) == ".") s = "0" // s
        if (s(1:min(2, len(s))) == "-.") s = "-0" // s(2:)
    end function general_text

    function exponent_text(e) result(s)
        !! An exponent written +005 as E+05 does: sign and two digits at least.
        character(*), intent(in) :: e
        character(len=:), allocatable :: s
        integer :: n, ios
        character(len=8) :: t
        read (e, *, iostat=ios) n
        write (t, '(i2.2)') abs(n)
        s = merge("-", "+", n < 0) // trim(t)
    end function exponent_text

    integer function compare_values(a, b) result(c)
        !! -1, 0 or 1 as a is below, equal to or above b in spreadsheet
        !! order: numbers below texts below truth values, texts without
        !! regard to case; empty as 0 or "" as the other.
        type(value_t), intent(in) :: a, b
        integer :: ra, rb
        type(value_t) :: x, y
        x = a
        y = b
        if (x%kind == V_EMPTY) x = blank_like(y)
        if (y%kind == V_EMPTY) y = blank_like(x)
        ra = rank(x)
        rb = rank(y)
        if (ra /= rb) then
            c = merge(-1, 1, ra < rb)
            return
        end if
        c = 0
        select case (x%kind)
        case (V_NUMBER)
            if (x%num < y%num) c = -1
            if (x%num > y%num) c = 1
        case (V_TEXT)
            if (upper(x%text) < upper(y%text)) c = -1
            if (upper(x%text) > upper(y%text)) c = 1
        case (V_BOOL)
            if (x%bool .neqv. y%bool) c = merge(1, -1, x%bool)
        end select
    contains
        integer function rank(v)
            type(value_t), intent(in) :: v
            select case (v%kind)
            case (V_NUMBER, V_EMPTY); rank = 1
            case (V_TEXT); rank = 2
            case default; rank = 3
            end select
        end function rank
        function blank_like(v) result(w)
            type(value_t), intent(in) :: v
            type(value_t) :: w
            select case (v%kind)
            case (V_TEXT); w = text_value("")
            case (V_BOOL); w = bool_value(.false.)
            case default; w = number_value(0.0_dp)
            end select
        end function blank_like
    end function compare_values

    pure function upper(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "a" .and. s(k:k) <= "z") u(k:k) = achar(iachar(s(k:k)) - 32)
        end do
    end function upper

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: t
        write (t, '(i0)') n
        s = trim(t)
    end function itoa
end module fortsheet_value
