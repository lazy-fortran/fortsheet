module fortsheet_formula
    !! Formulas as spreadsheets write them, parsed into a tree: numbers,
    !! texts in double quotes, TRUE and FALSE, errors (#DIV/0! ...), cell
    !! and range references (B7, $B$7, A1:C3, A:A, 1:3, Sheet2!A1,
    !! 'My sheet'!A1:B2), function calls, and the operators by precedence:
    !! comparisons (= <> < > <= >=), & (joining texts), + and -, * and /,
    !! ^, a trailing %, and a leading - or +, which binds tightest
    !! (-2^2 is 4, as in Excel).
    use fortsheet_value, only: dp
    use fortsheet_ref, only: parse_cell, column_number
    use fortsheet_book, only: MAX_ROW, MAX_COL
    implicit none
    private

    integer, parameter, public :: N_NUM = 1, N_STR = 2, N_BOOL = 3, N_ERR = 4, N_REF = 5, N_FUNC = 6, &
        N_BINOP = 7, N_NEG = 8, N_PCT = 9

    type, public :: node_t
        integer :: kind = 0
        real(dp) :: num = 0.0_dp
        ! a text, an error's code, a function's name in capitals, an
        ! operator, or a reference's sheet name ("" its own sheet)
        character(len=:), allocatable :: text
        ! a reference: rows and columns of its corners (one cell: both alike)
        integer :: r1 = 0, c1 = 0, r2 = 0, c2 = 0
        ! children: the first and each one's next; their number
        integer :: first = 0, next = 0, nargs = 0
    end type node_t

    type, public :: formula_t
        type(node_t), allocatable :: nodes(:)
        integer :: n = 0, root = 0
        ! "" when it parsed, else why not
        character(len=:), allocatable :: error
    end type formula_t

    public :: formula_parse

contains

    subroutine formula_parse(text, f)
        !! The tree of formula `text` (with or without its leading =).
        character(*), intent(in) :: text
        type(formula_t), intent(out) :: f
        integer :: at
        allocate (f%nodes(16))
        f%error = ""
        at = 1
        call blanks()
        if (at <= len(text)) then
            if (text(at:at) == "=") at = at + 1
        end if
        f%root = comparison()
        call blanks()
        if (len(f%error) == 0 .and. at <= len(text)) f%error = "unexpected " // text(at:)
    contains
        integer function add(kind) result(k)
            integer, intent(in) :: kind
            type(node_t), allocatable :: grown(:)
            integer :: j
            if (f%n == size(f%nodes)) then
                allocate (grown(2 * f%n))
                do j = 1, f%n
                    grown(j) = f%nodes(j)
                end do
                call move_alloc(grown, f%nodes)
            end if
            f%n = f%n + 1
            k = f%n
            f%nodes(k)%kind = kind
            f%nodes(k)%text = ""
        end function add

        integer function binary(op, a, b) result(k)
            character(*), intent(in) :: op
            integer, intent(in) :: a, b
            k = add(N_BINOP)
            f%nodes(k)%text = op
            f%nodes(k)%first = a
            f%nodes(a)%next = b
            f%nodes(k)%nargs = 2
        end function binary

        recursive integer function comparison() result(k)
            integer :: b
            character(len=2) :: op
            k = joined()
            do
                call blanks()
                op = ""
                if (looking("<>")) then
                    op = "<>"
                else if (looking("<=")) then
                    op = "<="
                else if (looking(">=")) then
                    op = ">="
                else if (looking("=")) then
                    op = "="
                else if (looking("<")) then
                    op = "<"
                else if (looking(">")) then
                    op = ">"
                end if
                if (len_trim(op) == 0) return
                at = at + len_trim(op)
                b = joined()
                k = binary(trim(op), k, b)
            end do
        end function comparison

        recursive integer function joined() result(k)
            integer :: b
            k = sum_of()
            do
                call blanks()
                if (.not. looking("&")) return
                at = at + 1
                b = sum_of()
                k = binary("&", k, b)
            end do
        end function joined

        recursive integer function sum_of() result(k)
            integer :: b
            character :: op
            k = product_of()
            do
                call blanks()
                if (at > len(text)) return
                op = text(at:at)
                if (op /= "+" .and. op /= "-") return
                at = at + 1
                b = product_of()
                k = binary(op, k, b)
            end do
        end function sum_of

        recursive integer function product_of() result(k)
            integer :: b
            character :: op
            k = power_of()
            do
                call blanks()
                if (at > len(text)) return
                op = text(at:at)
                if (op /= "*" .and. op /= "/") return
                at = at + 1
                b = power_of()
                k = binary(op, k, b)
            end do
        end function product_of

        recursive integer function power_of() result(k)
            integer :: b
            k = percent_of()
            do
                call blanks()
                if (.not. looking("^")) return
                at = at + 1
                b = percent_of()
                k = binary("^", k, b)
            end do
        end function power_of

        recursive integer function percent_of() result(k)
            integer :: a
            k = unary()
            do
                call blanks()
                if (.not. looking("%")) return
                at = at + 1
                a = k
                k = add(N_PCT)
                f%nodes(k)%first = a
                f%nodes(k)%nargs = 1
            end do
        end function percent_of

        recursive integer function unary() result(k)
            integer :: a
            call blanks()
            if (looking("-")) then
                at = at + 1
                a = unary()
                k = add(N_NEG)
                f%nodes(k)%first = a
                f%nodes(k)%nargs = 1
                return
            end if
            if (looking("+")) then
                at = at + 1
                k = unary()
                return
            end if
            k = atom()
        end function unary

        recursive integer function atom() result(k)
            integer :: s, e, a, last, ios
            character(len=:), allocatable :: word, sheet
            k = add(N_ERR)
            call blanks()
            if (at > len(text)) then
                call fail("a value is missing")
                return
            end if
            select case (text(at:at))
            case ("(")
                at = at + 1
                k = comparison()
                call expect(")")
            case ('"')
                f%nodes(k)%kind = N_STR
                f%nodes(k)%text = quoted('"')
            case ("#")
                s = at
                do while (at <= len(text))
                    if (scan(text(at:at), " ,;)+-*/^&=<>") > 0 .and. at > s) exit
                    at = at + 1
                    if (text(at - 1:at - 1) == "!" .or. text(at - 1:at - 1) == "?") exit
                end do
                f%nodes(k)%kind = N_ERR
                f%nodes(k)%text = text(s:at - 1)
                if (f%nodes(k)%text == "#N/A") then
                    continue
                end if
            case ("0":"9", ".")
                s = at
                call number_end()
                ! a range of rows such as 1:3
                if (at <= len(text)) then
                    if (text(at:at) == ":" .and. verify(text(s:at - 1), "0123456789") == 0) then
                        e = at + 1
                        at = e
                        do while (at <= len(text))
                            if (index("0123456789$", text(at:at)) == 0) exit
                            at = at + 1
                        end do
                        f%nodes(k)%kind = N_REF
                        read (text(s:e - 2), *, iostat=ios) f%nodes(k)%r1
                        read (text(e:at - 1), *, iostat=ios) f%nodes(k)%r2
                        f%nodes(k)%c1 = 1
                        f%nodes(k)%c2 = MAX_COL
                        call order_corners(k)
                        return
                    end if
                end if
                f%nodes(k)%kind = N_NUM
                read (text(s:at - 1), *, iostat=ios) f%nodes(k)%num
                if (ios /= 0) call fail("not a number: " // text(s:at - 1))
            case ("'")
                sheet = quoted("'")
                call expect("!")
                call reference(k, sheet)
            case default
                s = at
                do while (at <= len(text))
                    if (index("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_.$", &
                        text(at:at)) == 0) exit
                    at = at + 1
                end do
                if (at == s) then
                    call fail("unexpected " // text(at:))
                    return
                end if
                word = text(s:at - 1)
                if (at <= len(text)) then
                    if (text(at:at) == "!") then
                        at = at + 1
                        call reference(k, word)
                        return
                    end if
                    if (text(at:at) == "(") then
                        at = at + 1
                        f%nodes(k)%kind = N_FUNC
                        f%nodes(k)%text = upper(word)
                        last = 0
                        call blanks()
                        if (looking(")")) then
                            at = at + 1
                            return
                        end if
                        do
                            a = comparison()
                            if (last == 0) then
                                f%nodes(k)%first = a
                            else
                                f%nodes(last)%next = a
                            end if
                            last = a
                            f%nodes(k)%nargs = f%nodes(k)%nargs + 1
                            call blanks()
                            if (looking(",") .or. looking(";")) then
                                at = at + 1
                                cycle
                            end if
                            call expect(")")
                            exit
                        end do
                        return
                    end if
                end if
                select case (upper(word))
                case ("TRUE")
                    f%nodes(k)%kind = N_BOOL
                    f%nodes(k)%num = 1.0_dp
                    return
                case ("FALSE")
                    f%nodes(k)%kind = N_BOOL
                    f%nodes(k)%num = 0.0_dp
                    return
                end select
                at = s
                call reference(k, "")
            end select
        end function atom

        subroutine reference(k, sheet)
            !! A cell or range reference from `at` into node k.
            integer, intent(in) :: k
            character(*), intent(in) :: sheet
            integer :: s, r, c
            character(len=:), allocatable :: a, b
            f%nodes(k)%kind = N_REF
            f%nodes(k)%text = sheet
            a = ref_word()
            b = ""
            if (at <= len(text)) then
                if (text(at:at) == ":") then
                    at = at + 1
                    s = at
                    b = ref_word()
                end if
            end if
            if (corner(a, f%nodes(k)%r1, f%nodes(k)%c1, .true.)) then
                if (len(b) == 0) then
                    f%nodes(k)%r2 = f%nodes(k)%r1
                    f%nodes(k)%c2 = f%nodes(k)%c1
                    if (f%nodes(k)%r1 == 0 .or. f%nodes(k)%c1 == 0) call fail("not a cell: " // a)
                    return
                end if
                if (corner(b, r, c, .false.)) then
                    f%nodes(k)%r2 = r
                    f%nodes(k)%c2 = c
                    ! whole columns (A:C) and whole rows
                    if (f%nodes(k)%r1 == 0 .and. f%nodes(k)%r2 == MAX_ROW) f%nodes(k)%r1 = 1
                    if (f%nodes(k)%c1 == 0 .and. f%nodes(k)%c2 == MAX_COL) f%nodes(k)%c1 = 1
                    if (f%nodes(k)%r1 == 0) f%nodes(k)%r1 = 1
                    if (f%nodes(k)%c1 == 0) f%nodes(k)%c1 = 1
                    call order_corners(k)
                    return
                end if
            end if
            f%nodes(k)%kind = N_ERR
            f%nodes(k)%text = "#NAME?"
        end subroutine reference

        logical function corner(word, r, c, first)
            !! A corner of a range: a cell, a column (A) or a row (3).
            character(*), intent(in) :: word
            integer, intent(out) :: r, c
            logical, intent(in) :: first
            character(len=:), allocatable :: w
            integer :: ios
            corner = parse_cell(word, r, c)
            if (corner) return
            w = word
            if (len(w) > 0) then
                if (w(1:1) == "$") w = w(2:)
            end if
            if (len(w) == 0) return
            if (verify(w, "0123456789") == 0) then
                read (w, *, iostat=ios) r
                c = merge(0, MAX_COL, first)
                corner = ios == 0
            else if (column_number(w) > 0 .and. len(w) <= 3) then
                c = column_number(w)
                r = merge(0, MAX_ROW, first)
                corner = .true.
            end if
        end function corner

        subroutine order_corners(k)
            integer, intent(in) :: k
            integer :: t
            if (f%nodes(k)%r1 > f%nodes(k)%r2) then
                t = f%nodes(k)%r1
                f%nodes(k)%r1 = f%nodes(k)%r2
                f%nodes(k)%r2 = t
            end if
            if (f%nodes(k)%c1 > f%nodes(k)%c2) then
                t = f%nodes(k)%c1
                f%nodes(k)%c1 = f%nodes(k)%c2
                f%nodes(k)%c2 = t
            end if
        end subroutine order_corners

        function ref_word() result(w)
            integer :: s
            character(len=:), allocatable :: w
            s = at
            do while (at <= len(text))
                if (index("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789$", text(at:at)) == 0) exit
                at = at + 1
            end do
            w = text(s:at - 1)
        end function ref_word

        subroutine number_end()
            do while (at <= len(text))
                if (index("0123456789.", text(at:at)) > 0) then
                    at = at + 1
                else if ((text(at:at) == "e" .or. text(at:at) == "E") .and. at < len(text)) then
                    if (index("0123456789+-", text(at + 1:at + 1)) == 0) exit
                    at = at + 2
                else
                    exit
                end if
            end do
        end subroutine number_end

        function quoted(q) result(s)
            !! A text in quotes q from `at`, doubled quotes as one.
            character, intent(in) :: q
            character(len=:), allocatable :: s
            s = ""
            at = at + 1
            do while (at <= len(text))
                if (text(at:at) == q) then
                    if (at < len(text)) then
                        if (text(at + 1:at + 1) == q) then
                            s = s // q
                            at = at + 2
                            cycle
                        end if
                    end if
                    at = at + 1
                    return
                end if
                s = s // text(at:at)
                at = at + 1
            end do
            call fail("a text is not closed")
        end function quoted

        logical function looking(s)
            character(*), intent(in) :: s
            looking = .false.
            if (at + len(s) - 1 > len(text)) return
            looking = text(at:at + len(s) - 1) == s
        end function looking

        subroutine expect(c)
            character(*), intent(in) :: c
            call blanks()
            if (looking(c)) then
                at = at + len(c)
            else
                call fail("expected " // c)
            end if
        end subroutine expect

        subroutine fail(why)
            character(*), intent(in) :: why
            if (len(f%error) == 0) f%error = why
            at = len(text) + 1
        end subroutine fail

        subroutine blanks()
            do while (at <= len(text))
                if (text(at:at) /= " " .and. text(at:at) /= achar(10)) exit
                at = at + 1
            end do
        end subroutine blanks
    end subroutine formula_parse

    pure function upper(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "a" .and. s(k:k) <= "z") u(k:k) = achar(iachar(s(k:k)) - 32)
        end do
    end function upper
end module fortsheet_formula
