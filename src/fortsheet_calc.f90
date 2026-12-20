module fortsheet_calc
    !! Formulas calculated: each formula cell evaluated once its precedents
    !! are, on demand, with cycles reported as #CIRC!; after an edit only
    !! the cells that depend on the changed one, directly or not, again.
    !! Arithmetic, comparisons, texts, logic, lookups and statistics follow
    !! Excel's and LibreOffice's rules: empty cells count as 0 or "",
    !! functions over ranges skip texts and truth values, errors propagate.
    use fortsheet_value
    use fortsheet_book
    use fortsheet_formula
    implicit none
    private

    public :: book_calculate, book_set, book_set_text, cell_evaluate, formula_value, criterion_meets

    ! states of a formula cell while a calculation runs
    integer, parameter :: CLEAN = 0, DIRTY = 1, BUSY = 2

    type :: arg_t
        !! A function's argument: a value, or a range of a sheet.
        type(value_t) :: v
        logical :: range = .false.
        integer :: sheet = 0, r1 = 0, c1 = 0, r2 = 0, c2 = 0
    end type arg_t

    type :: state_t
        integer, allocatable :: s(:)
    end type state_t

    type(state_t), allocatable, save :: states(:)

contains

    subroutine book_calculate(b)
        !! Every formula of every sheet calculated afresh.
        type(book_t), intent(inout) :: b
        integer :: k, j
        call prepare(b, .true.)
        do k = 1, size(b%sheets)
            do j = 1, b%sheets(k)%n
                if (states(k)%s(j) == DIRTY) call cell_evaluate(b, k, j)
            end do
        end do
    end subroutine book_calculate

    subroutine book_set(b, sheet, row, col, entry)
        !! Cell (row, col) of `sheet` set as typed: = starts a formula, a
        !! number becomes a number, TRUE and FALSE truth values, "" empties
        !! it, the rest is text; then the cells depending on it calculated
        !! again (only those).
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, row, col
        character(*), intent(in) :: entry
        real(dp) :: x
        if (len(entry) == 0) then
            call sheet_clear(b%sheets(sheet), row, col)
        else if (entry(1:1) == "=" .and. len(entry) > 1) then
            call sheet_set_formula(b%sheets(sheet), row, col, entry(2:))
        else if (reads_as_number(entry, x)) then
            call sheet_set_value(b%sheets(sheet), row, col, number_value(x))
        else if (upper(entry) == "TRUE" .or. upper(entry) == "FALSE") then
            call sheet_set_value(b%sheets(sheet), row, col, bool_value(upper(entry) == "TRUE"))
        else
            call sheet_set_value(b%sheets(sheet), row, col, text_value(entry))
        end if
        call recalculate_from(b, sheet, row, col)
    end subroutine book_set

    subroutine book_set_text(b, sheet, row, col, text)
        !! Cell (row, col) holds the text `text` as it is (no formula, no
        !! number), and its dependents are calculated again.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, row, col
        character(*), intent(in) :: text
        call sheet_set_value(b%sheets(sheet), row, col, text_value(text))
        call recalculate_from(b, sheet, row, col)
    end subroutine book_set_text

    subroutine recalculate_from(b, sheet, row, col)
        !! The formulas that depend on cell (row, col) of `sheet`, and those
        !! that depend on them, calculated again; a changed formula itself
        !! too.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, row, col
        integer :: k, j, n_new
        logical :: grew
        call prepare(b, .false.)
        k = sheet_find(b%sheets(sheet), row, col)
        if (k > 0) then
            if (len(b%sheets(sheet)%cells(k)%formula) > 0) states(sheet)%s(k) = DIRTY
        end if
        ! mark the dependents, again until no more are found
        call mark_dependents(b, sheet, row, row, col, col)
        do
            grew = .false.
            do k = 1, size(b%sheets)
                n_new = 0
                do j = 1, b%sheets(k)%n
                    if (iand(states(k)%s(j), 15) /= DIRTY) cycle
                    if (marked(k, j)) cycle
                    call mark_dependents(b, k, b%sheets(k)%cells(j)%row, b%sheets(k)%cells(j)%row, &
                        b%sheets(k)%cells(j)%col, b%sheets(k)%cells(j)%col)
                    call set_marked(k, j)
                    grew = .true.
                end do
            end do
            if (.not. grew) exit
        end do
        do k = 1, size(b%sheets)
            do j = 1, b%sheets(k)%n
                if (iand(states(k)%s(j), 15) == DIRTY) call cell_evaluate(b, k, j)
            end do
        end do
    end subroutine recalculate_from

    ! cells whose dependents have been marked (bit 4 of their state)
    logical function marked(k, j)
        integer, intent(in) :: k, j
        marked = btest(states(k)%s(j), 4)
    end function marked

    subroutine set_marked(k, j)
        integer, intent(in) :: k, j
        states(k)%s(j) = ibset(states(k)%s(j), 4)
    end subroutine set_marked

    subroutine mark_dependents(b, sheet, r1, r2, c1, c2)
        !! The formula cells that refer to any cell of rows r1..r2, columns
        !! c1..c2 of `sheet` marked dirty.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, r1, r2, c1, c2
        type(formula_t) :: f
        integer :: k, j, q, own
        do k = 1, size(b%sheets)
            do j = 1, b%sheets(k)%n
                if (len(b%sheets(k)%cells(j)%formula) == 0) cycle
                if (iand(states(k)%s(j), 15) == DIRTY) cycle
                call formula_parse(b%sheets(k)%cells(j)%formula, f)
                do q = 1, f%n
                    if (f%nodes(q)%kind /= N_REF) cycle
                    own = k
                    if (len(f%nodes(q)%text) > 0) own = book_sheet(b, f%nodes(q)%text)
                    if (own /= sheet) cycle
                    if (f%nodes(q)%r2 < r1 .or. f%nodes(q)%r1 > r2) cycle
                    if (f%nodes(q)%c2 < c1 .or. f%nodes(q)%c1 > c2) cycle
                    states(k)%s(j) = DIRTY
                    exit
                end do
            end do
        end do
    end subroutine mark_dependents

    subroutine prepare(b, all_dirty)
        !! The calculation states, sized to the sheets; every formula dirty
        !! when asked, else all clean.
        type(book_t), intent(in) :: b
        logical, intent(in) :: all_dirty
        integer :: k, j
        if (allocated(states)) deallocate (states)
        allocate (states(size(b%sheets)))
        do k = 1, size(b%sheets)
            allocate (states(k)%s(max(1, b%sheets(k)%n)))
            states(k)%s = CLEAN
            if (.not. all_dirty) cycle
            do j = 1, b%sheets(k)%n
                if (len(b%sheets(k)%cells(j)%formula) > 0) states(k)%s(j) = DIRTY
            end do
        end do
    end subroutine prepare

    recursive subroutine cell_evaluate(b, sheet, j)
        !! Formula cell j of `sheet` calculated, its precedents first.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, j
        type(formula_t) :: f
        type(arg_t) :: r
        states(sheet)%s(j) = BUSY
        call formula_parse(b%sheets(sheet)%cells(j)%formula, f)
        if (len(f%error) > 0 .or. f%root == 0) then
            b%sheets(sheet)%cells(j)%value = error_value("#NAME?")
        else
            r = eval(b, sheet, f, f%root)
            b%sheets(sheet)%cells(j)%value = scalar(b, r, sheet, b%sheets(sheet)%cells(j)%row, &
                b%sheets(sheet)%cells(j)%col)
        end if
        ! a formula giving an empty cell shows 0
        if (b%sheets(sheet)%cells(j)%value%kind == V_EMPTY) b%sheets(sheet)%cells(j)%value = number_value(0.0_dp)
        states(sheet)%s(j) = CLEAN
    end subroutine cell_evaluate

    function formula_value(b, sheet, text) result(v)
        !! The value of formula `text` as if in `sheet` (not stored).
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet
        character(*), intent(in) :: text
        type(value_t) :: v
        type(formula_t) :: f
        type(arg_t) :: r
        if (.not. allocated(states)) call prepare(b, .false.)
        if (size(states) /= size(b%sheets)) call prepare(b, .false.)
        call formula_parse(text, f)
        if (len(f%error) > 0) then
            v = error_value("#NAME?")
            return
        end if
        r = eval(b, sheet, f, f%root)
        v = scalar(b, r, sheet, 0, 0)
    end function formula_value

    recursive function cell_value(b, sheet, row, col) result(v)
        !! A cell's value, a dirty formula calculated first; a cycle #CIRC!.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, row, col
        type(value_t) :: v
        integer :: k
        k = sheet_find(b%sheets(sheet), row, col)
        if (k == 0) then
            v = empty_value()
            return
        end if
        if (k <= size(states(sheet)%s)) then
            if (iand(states(sheet)%s(k), 15) == BUSY) then
                v = error_value("#CIRC!")
                return
            end if
            if (iand(states(sheet)%s(k), 15) == DIRTY) call cell_evaluate(b, sheet, k)
        end if
        v = b%sheets(sheet)%cells(k)%value
    end function cell_value

    recursive function scalar(b, a, sheet, row, col) result(v)
        !! An argument as one value: a one-cell range its cell's; a longer
        !! range the cell in the formula's row or column (implicit
        !! intersection), else #VALUE!.
        type(book_t), intent(inout) :: b
        type(arg_t), intent(in) :: a
        integer, intent(in) :: sheet, row, col
        type(value_t) :: v
        if (.not. a%range) then
            v = a%v
            return
        end if
        if (a%r1 == a%r2 .and. a%c1 == a%c2) then
            v = cell_value(b, a%sheet, a%r1, a%c1)
        else if (a%c1 == a%c2 .and. row >= a%r1 .and. row <= a%r2 .and. a%sheet == sheet) then
            v = cell_value(b, a%sheet, row, a%c1)
        else if (a%r1 == a%r2 .and. col >= a%c1 .and. col <= a%c2 .and. a%sheet == sheet) then
            v = cell_value(b, a%sheet, a%r1, col)
        else
            v = error_value("#VALUE!")
        end if
    end function scalar

    recursive function eval(b, sheet, f, k) result(r)
        !! Node k of formula f in `sheet`.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, k
        type(formula_t), intent(in) :: f
        type(arg_t) :: r
        type(arg_t) :: x, y
        type(value_t) :: u, w
        real(dp) :: p, q
        character(len=:), allocatable :: e1, e2
        integer :: c
        select case (f%nodes(k)%kind)
        case (N_NUM)
            r%v = number_value(f%nodes(k)%num)
        case (N_STR)
            r%v = text_value(f%nodes(k)%text)
        case (N_BOOL)
            r%v = bool_value(f%nodes(k)%num /= 0.0_dp)
        case (N_ERR)
            r%v = error_value(f%nodes(k)%text)
        case (N_REF)
            r%range = .true.
            r%sheet = sheet
            if (len(f%nodes(k)%text) > 0) r%sheet = book_sheet(b, f%nodes(k)%text)
            if (r%sheet == 0) then
                r%range = .false.
                r%v = error_value("#REF!")
                return
            end if
            r%r1 = f%nodes(k)%r1
            r%c1 = f%nodes(k)%c1
            r%r2 = f%nodes(k)%r2
            r%c2 = f%nodes(k)%c2
        case (N_NEG, N_PCT)
            x = eval(b, sheet, f, f%nodes(k)%first)
            u = scalar(b, x, sheet, 0, 0)
            call to_number(u, p, e1)
            if (len(e1) > 0) then
                r%v = error_value(e1)
            else if (f%nodes(k)%kind == N_NEG) then
                r%v = number_value(-p)
            else
                r%v = number_value(p / 100.0_dp)
            end if
        case (N_BINOP)
            x = eval(b, sheet, f, f%nodes(k)%first)
            y = eval(b, sheet, f, f%nodes(f%nodes(k)%first)%next)
            u = scalar(b, x, sheet, 0, 0)
            w = scalar(b, y, sheet, 0, 0)
            select case (f%nodes(k)%text)
            case ("&")
                if (is_error(u)) then
                    r%v = u
                else if (is_error(w)) then
                    r%v = w
                else
                    r%v = text_value(to_text(u) // to_text(w))
                end if
            case ("=", "<>", "<", ">", "<=", ">=")
                if (is_error(u)) then
                    r%v = u
                else if (is_error(w)) then
                    r%v = w
                else
                    c = compare_values(u, w)
                    select case (f%nodes(k)%text)
                    case ("="); r%v = bool_value(c == 0)
                    case ("<>"); r%v = bool_value(c /= 0)
                    case ("<"); r%v = bool_value(c < 0)
                    case (">"); r%v = bool_value(c > 0)
                    case ("<="); r%v = bool_value(c <= 0)
                    case default; r%v = bool_value(c >= 0)
                    end select
                end if
            case default
                call to_number(u, p, e1)
                call to_number(w, q, e2)
                if (len(e1) > 0) then
                    r%v = error_value(e1)
                else if (len(e2) > 0) then
                    r%v = error_value(e2)
                else
                    select case (f%nodes(k)%text)
                    case ("+"); r%v = number_value(p + q)
                    case ("-"); r%v = number_value(p - q)
                    case ("*"); r%v = number_value(p * q)
                    case ("/")
                        if (q == 0.0_dp) then
                            r%v = error_value("#DIV/0!")
                        else
                            r%v = number_value(p / q)
                        end if
                    case ("^")
                        if (p == 0.0_dp .and. q == 0.0_dp) then
                            r%v = error_value("#NUM!")
                        else if (p < 0.0_dp .and. q /= aint(q)) then
                            r%v = error_value("#NUM!")
                        else if (p == 0.0_dp .and. q < 0.0_dp) then
                            r%v = error_value("#DIV/0!")
                        else
                            r%v = number_value(p**q)
                        end if
                    end select
                end if
            end select
        case (N_FUNC)
            r = call_function(b, sheet, f, k)
        end select
        if (.not. r%range .and. r%v%kind == V_NUMBER) then
            if (r%v%num /= r%v%num .or. abs(r%v%num) > huge(1.0_dp)) r%v = error_value("#NUM!")
        end if
    end function eval

    recursive function call_function(b, sheet, f, k) result(r)
        !! Function node k: its arguments evaluated as the function needs.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet, k
        type(formula_t), intent(in) :: f
        type(arg_t) :: r
        type(arg_t), allocatable :: a(:)
        integer :: n, j, q
        character(len=:), allocatable :: name
        name = f%nodes(k)%text
        n = f%nodes(k)%nargs
        ! IF, IFERROR, IFNA and CHOOSE evaluate only the branch they take
        select case (name)
        case ("IF")
            r = lazy_if()
            return
        case ("IFERROR", "IFNA")
            r = lazy_iferror()
            return
        case ("CHOOSE")
            r = lazy_choose()
            return
        end select
        allocate (a(n))
        q = f%nodes(k)%first
        do j = 1, n
            a(j) = eval(b, sheet, f, q)
            q = f%nodes(q)%next
        end do
        r = apply(b, sheet, name, a)
    contains
        recursive function nth(i) result(node)
            integer, intent(in) :: i
            integer :: node, j
            node = f%nodes(k)%first
            do j = 2, i
                node = f%nodes(node)%next
            end do
        end function nth

        recursive function lazy_if() result(res)
            type(arg_t) :: res, c
            logical :: t
            character(len=:), allocatable :: e
            if (n < 2 .or. n > 3) then
                res%v = error_value("#VALUE!")
                return
            end if
            c = eval(b, sheet, f, nth(1))
            call to_bool(scalar(b, c, sheet, 0, 0), t, e)
            if (len(e) > 0) then
                res%v = error_value(e)
            else if (t) then
                res = eval(b, sheet, f, nth(2))
            else if (n == 3) then
                res = eval(b, sheet, f, nth(3))
            else
                res%v = bool_value(.false.)
            end if
            if (res%range) res%v = scalar(b, res, sheet, 0, 0)
            res%range = .false.
        end function lazy_if

        recursive function lazy_iferror() result(res)
            type(arg_t) :: res
            if (n /= 2) then
                res%v = error_value("#VALUE!")
                return
            end if
            res = eval(b, sheet, f, nth(1))
            res%v = scalar(b, res, sheet, 0, 0)
            res%range = .false.
            if (is_error(res%v)) then
                if (name == "IFERROR" .or. res%v%text == "#N/A") then
                    res = eval(b, sheet, f, nth(2))
                    res%v = scalar(b, res, sheet, 0, 0)
                    res%range = .false.
                end if
            end if
        end function lazy_iferror

        recursive function lazy_choose() result(res)
            type(arg_t) :: res, c
            real(dp) :: x
            character(len=:), allocatable :: e
            c = eval(b, sheet, f, nth(1))
            call to_number(scalar(b, c, sheet, 0, 0), x, e)
            if (len(e) > 0) then
                res%v = error_value(e)
            else if (int(x) < 1 .or. int(x) > n - 1) then
                res%v = error_value("#VALUE!")
            else
                res = eval(b, sheet, f, nth(int(x) + 1))
            end if
        end function lazy_choose
    end function call_function

    recursive function apply(b, sheet, name, a) result(r)
        !! Function `name` on its evaluated arguments.
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet
        character(*), intent(in) :: name
        type(arg_t), intent(in) :: a(:)
        type(arg_t) :: r
        real(dp), allocatable :: xs(:)
        real(dp) :: x, y, z
        character(len=:), allocatable :: e, s, t
        integer :: n, j, cnt
        logical :: bb
        n = size(a)
        select case (name)
        case ("SUM", "AVERAGE", "MIN", "MAX", "PRODUCT", "COUNT", "MEDIAN", "STDEV", "STDEV.S", "STDEVP", &
            "STDEV.P", "VAR", "VAR.S", "VARP", "VAR.P", "AVERAGEA", "LARGE", "SMALL")
            if (name == "LARGE" .or. name == "SMALL") then
                call numbers(a(1:1), xs, e)
            else
                call numbers(a, xs, e)
            end if
            if (len(e) > 0) then
                r%v = error_value(e)
                return
            end if
            select case (name)
            case ("SUM"); r%v = number_value(sum(xs))
            case ("PRODUCT"); r%v = number_value(merge(product(xs), 0.0_dp, size(xs) > 0))
            case ("COUNT"); r%v = number_value(real(size(xs), dp))
            case ("AVERAGE", "AVERAGEA")
                if (size(xs) == 0) then
                    r%v = error_value("#DIV/0!")
                else
                    r%v = number_value(sum(xs) / size(xs))
                end if
            case ("MIN"); r%v = number_value(merge(minval(xs), 0.0_dp, size(xs) > 0))
            case ("MAX"); r%v = number_value(merge(maxval(xs), 0.0_dp, size(xs) > 0))
            case ("MEDIAN")
                if (size(xs) == 0) then
                    r%v = error_value("#NUM!")
                else
                    call sort(xs)
                    if (mod(size(xs), 2) == 1) then
                        r%v = number_value(xs(size(xs) / 2 + 1))
                    else
                        r%v = number_value(0.5_dp * (xs(size(xs) / 2) + xs(size(xs) / 2 + 1)))
                    end if
                end if
            case ("STDEV", "STDEV.S", "VAR", "VAR.S")
                if (size(xs) < 2) then
                    r%v = error_value("#DIV/0!")
                else
                    x = sum((xs - sum(xs) / size(xs))**2) / (size(xs) - 1)
                    r%v = number_value(merge(sqrt(x), x, name(1:3) == "STD"))
                end if
            case ("STDEVP", "STDEV.P", "VARP", "VAR.P")
                if (size(xs) < 1) then
                    r%v = error_value("#DIV/0!")
                else
                    x = sum((xs - sum(xs) / size(xs))**2) / size(xs)
                    r%v = number_value(merge(sqrt(x), x, name(1:3) == "STD"))
                end if
            case ("LARGE", "SMALL")
                call num_arg(2, x)
                if (len(e) > 0) return
                j = int(x)
                if (j < 1 .or. j > size(xs)) then
                    r%v = error_value("#NUM!")
                else
                    call sort(xs)
                    if (name == "LARGE") then
                        r%v = number_value(xs(size(xs) - j + 1))
                    else
                        r%v = number_value(xs(j))
                    end if
                end if
            end select
        case ("COUNTA", "COUNTBLANK")
            cnt = 0
            do j = 1, n
                call count_values(a(j), name == "COUNTA", cnt)
            end do
            r%v = number_value(real(cnt, dp))
        case ("ABS", "INT", "SQRT", "EXP", "LN", "LOG10", "SIN", "COS", "TAN", "ASIN", "ACOS", "ATAN", &
            "SIGN", "EVEN", "ODD", "FACT", "RADIANS", "DEGREES")
            if (.not. arity(1, 1)) return
            call num_arg(1, x)
            if (len(e) > 0) return
            select case (name)
            case ("ABS"); r%v = number_value(abs(x))
            case ("INT"); r%v = number_value(real(floor(x), dp))
            case ("SQRT"); r%v = merge_num(sqrt(max(x, 0.0_dp)), x >= 0.0_dp, "#NUM!")
            case ("EXP"); r%v = number_value(exp(x))
            case ("LN"); r%v = merge_num(log(max(x, tiny(x))), x > 0.0_dp, "#NUM!")
            case ("LOG10"); r%v = merge_num(log10(max(x, tiny(x))), x > 0.0_dp, "#NUM!")
            case ("SIN"); r%v = number_value(sin(x))
            case ("COS"); r%v = number_value(cos(x))
            case ("TAN"); r%v = number_value(tan(x))
            case ("ASIN"); r%v = merge_num(asin(max(-1.0_dp, min(1.0_dp, x))), abs(x) <= 1.0_dp, "#NUM!")
            case ("ACOS"); r%v = merge_num(acos(max(-1.0_dp, min(1.0_dp, x))), abs(x) <= 1.0_dp, "#NUM!")
            case ("ATAN"); r%v = number_value(atan(x))
            case ("SIGN"); r%v = number_value(sign(1.0_dp, x) * merge(0.0_dp, 1.0_dp, x == 0.0_dp))
            case ("EVEN"); r%v = number_value(sign(2.0_dp * ceiling(abs(x) / 2.0_dp), x))
            case ("ODD")
                y = real(ceiling(abs(x)), dp)
                if (mod(y, 2.0_dp) == 0.0_dp) y = y + 1.0_dp
                r%v = number_value(sign(y, x))
            case ("FACT")
                if (x < 0.0_dp) then
                    r%v = error_value("#NUM!")
                else
                    r%v = number_value(gamma(aint(x) + 1.0_dp))
                end if
            case ("RADIANS"); r%v = number_value(x * acos(-1.0_dp) / 180.0_dp)
            case ("DEGREES"); r%v = number_value(x * 180.0_dp / acos(-1.0_dp))
            end select
        case ("ROUND", "ROUNDUP", "ROUNDDOWN", "TRUNC")
            if (.not. arity(1, 2)) return
            call num_arg(1, x)
            if (len(e) > 0) return
            y = 0.0_dp
            if (n == 2) call num_arg(2, y)
            if (len(e) > 0) return
            z = 10.0_dp**int(y)
            select case (name)
            case ("ROUND"); r%v = number_value(sign(aint(abs(x) * z + 0.5_dp + 1.0e-9_dp * abs(x) * z), x) / z)
            case ("ROUNDUP"); r%v = number_value(sign(real(ceiling(abs(x) * z - 1.0e-9_dp), dp), x) / z)
            case default; r%v = number_value(aint(x * z) / z)
            end select
        case ("MOD", "POWER", "ATAN2", "LOG", "QUOTIENT", "CEILING", "FLOOR", "MROUND")
            if (.not. arity(1, 2)) return
            call num_arg(1, x)
            if (len(e) > 0) return
            y = merge(10.0_dp, 1.0_dp, name == "LOG")
            if (n == 2) call num_arg(2, y)
            if (len(e) > 0) return
            select case (name)
            case ("MOD")
                if (y == 0.0_dp) then
                    r%v = error_value("#DIV/0!")
                else
                    r%v = number_value(x - y * floor(x / y))
                end if
            case ("POWER"); r%v = number_value(x**y)
            case ("ATAN2"); r%v = number_value(atan2(y, x))
            case ("LOG")
                if (x <= 0.0_dp .or. y <= 0.0_dp .or. y == 1.0_dp) then
                    r%v = error_value("#NUM!")
                else
                    r%v = number_value(log(x) / log(y))
                end if
            case ("QUOTIENT")
                if (y == 0.0_dp) then
                    r%v = error_value("#DIV/0!")
                else
                    r%v = number_value(aint(x / y))
                end if
            case ("CEILING", "FLOOR", "MROUND")
                if (y == 0.0_dp) then
                    r%v = number_value(0.0_dp)
                else if (name == "CEILING") then
                    r%v = number_value(real(ceiling(x / y - 1.0e-12_dp), dp) * y)
                else if (name == "FLOOR") then
                    r%v = number_value(real(floor(x / y + 1.0e-12_dp), dp) * y)
                else
                    r%v = number_value(anint(x / y) * y)
                end if
            end select
        case ("PI")
            r%v = number_value(acos(-1.0_dp))
        case ("TRUE", "FALSE")
            r%v = bool_value(name == "TRUE")
        case ("NA")
            r%v = error_value("#N/A")
        case ("AND", "OR", "XOR")
            cnt = 0
            do j = 1, n
                call truths(a(j), cnt, e)
                if (len(e) > 0) then
                    r%v = error_value(e)
                    return
                end if
            end do
            ! cnt counts each TRUE as 1 and each FALSE as 1000000
            if (cnt == 0) then
                r%v = error_value("#VALUE!")
                return
            end if
            select case (name)
            case ("AND"); r%v = bool_value(cnt / 1000000 == 0)
            case ("OR"); r%v = bool_value(mod(cnt, 1000000) > 0)
            case default; r%v = bool_value(mod(mod(cnt, 1000000), 2) == 1)
            end select
        case ("NOT")
            if (.not. arity(1, 1)) return
            call to_bool(scalar(b, a(1), sheet, 0, 0), bb, e)
            if (len(e) > 0) then
                r%v = error_value(e)
            else
                r%v = bool_value(.not. bb)
            end if
        case ("ISBLANK", "ISNUMBER", "ISTEXT", "ISERROR", "ISERR", "ISNA", "ISLOGICAL", "ISNONTEXT")
            if (.not. arity(1, 1)) return
            r%v = scalar(b, a(1), sheet, 0, 0)
            select case (name)
            case ("ISBLANK"); bb = r%v%kind == V_EMPTY
            case ("ISNUMBER"); bb = r%v%kind == V_NUMBER
            case ("ISTEXT"); bb = r%v%kind == V_TEXT
            case ("ISNONTEXT"); bb = r%v%kind /= V_TEXT
            case ("ISLOGICAL"); bb = r%v%kind == V_BOOL
            case ("ISERROR"); bb = r%v%kind == V_ERROR
            case ("ISERR"); bb = r%v%kind == V_ERROR
                if (bb) bb = r%v%text /= "#N/A"
            case default; bb = r%v%kind == V_ERROR
                if (bb) bb = r%v%text == "#N/A"
            end select
            r%v = bool_value(bb)
        case ("CONCATENATE", "CONCAT")
            s = ""
            do j = 1, n
                if (a(j)%range .and. name == "CONCAT") then
                    call join_range(a(j), s, e)
                else
                    r%v = scalar(b, a(j), sheet, 0, 0)
                    if (is_error(r%v)) return
                    s = s // to_text(r%v)
                end if
            end do
            r%v = text_value(s)
        case ("LEN", "UPPER", "LOWER", "TRIM", "PROPER", "VALUE", "CODE", "CHAR")
            if (.not. arity(1, 1)) return
            r%v = scalar(b, a(1), sheet, 0, 0)
            if (is_error(r%v)) return
            s = to_text(r%v)
            select case (name)
            case ("LEN"); r%v = number_value(real(chars(s), dp))
            case ("UPPER"); r%v = text_value(upper(s))
            case ("LOWER"); r%v = text_value(lower(s))
            case ("TRIM"); r%v = text_value(squeeze(s))
            case ("PROPER"); r%v = text_value(proper(s))
            case ("VALUE")
                if (reads_as_number(s, x)) then
                    r%v = number_value(x)
                else
                    r%v = error_value("#VALUE!")
                end if
            case ("CODE")
                if (len(s) == 0) then
                    r%v = error_value("#VALUE!")
                else
                    r%v = number_value(real(iachar(s(1:1)), dp))
                end if
            case ("CHAR")
                call num_arg(1, x)
                if (len(e) > 0) return
                if (x < 1.0_dp .or. x > 255.0_dp) then
                    r%v = error_value("#VALUE!")
                else
                    r%v = text_value(achar(int(x)))
                end if
            end select
        case ("LEFT", "RIGHT")
            if (.not. arity(1, 2)) return
            r%v = scalar(b, a(1), sheet, 0, 0)
            if (is_error(r%v)) return
            s = to_text(r%v)
            x = 1.0_dp
            if (n == 2) call num_arg(2, x)
            if (len(e) > 0) return
            if (x < 0.0_dp) then
                r%v = error_value("#VALUE!")
            else if (name == "LEFT") then
                r%v = text_value(s(:min(len(s), int(x))))
            else
                r%v = text_value(s(max(1, len(s) - int(x) + 1):))
            end if
        case ("MID")
            if (.not. arity(3, 3)) return
            r%v = scalar(b, a(1), sheet, 0, 0)
            if (is_error(r%v)) return
            s = to_text(r%v)
            call num_arg(2, x)
            if (len(e) > 0) return
            call num_arg(3, y)
            if (len(e) > 0) return
            if (x < 1.0_dp .or. y < 0.0_dp) then
                r%v = error_value("#VALUE!")
            else
                r%v = text_value(s(min(len(s) + 1, int(x)):min(len(s), int(x) + int(y) - 1)))
            end if
        case ("REPT")
            if (.not. arity(2, 2)) return
            r%v = scalar(b, a(1), sheet, 0, 0)
            if (is_error(r%v)) return
            s = to_text(r%v)
            call num_arg(2, x)
            if (len(e) > 0) return
            r%v = text_value(repeat(s, max(0, int(x))))
        case ("FIND", "SEARCH")
            if (.not. arity(2, 3)) return
            t = to_text(scalar(b, a(1), sheet, 0, 0))
            s = to_text(scalar(b, a(2), sheet, 0, 0))
            x = 1.0_dp
            if (n == 3) call num_arg(3, x)
            if (len(e) > 0) return
            if (name == "SEARCH") then
                t = upper(t)
                s = upper(s)
            end if
            j = 0
            if (int(x) >= 1 .and. int(x) <= len(s) + 1) j = index(s(int(x):), t)
            if (j == 0) then
                r%v = error_value("#VALUE!")
            else
                r%v = number_value(real(j + int(x) - 1, dp))
            end if
        case ("SUBSTITUTE")
            if (.not. arity(3, 3)) return
            s = to_text(scalar(b, a(1), sheet, 0, 0))
            t = to_text(scalar(b, a(2), sheet, 0, 0))
            r%v = text_value(replaced(s, t, to_text(scalar(b, a(3), sheet, 0, 0))))
        case ("EXACT")
            if (.not. arity(2, 2)) return
            r%v = bool_value(to_text(scalar(b, a(1), sheet, 0, 0)) == to_text(scalar(b, a(2), sheet, 0, 0)))
        case ("ROW", "COLUMN", "ROWS", "COLUMNS")
            if (n == 0) then
                r%v = error_value("#VALUE!")
                return
            end if
            if (.not. a(1)%range) then
                r%v = error_value("#VALUE!")
            else
                select case (name)
                case ("ROW"); r%v = number_value(real(a(1)%r1, dp))
                case ("COLUMN"); r%v = number_value(real(a(1)%c1, dp))
                case ("ROWS"); r%v = number_value(real(a(1)%r2 - a(1)%r1 + 1, dp))
                case default; r%v = number_value(real(a(1)%c2 - a(1)%c1 + 1, dp))
                end select
            end if
        case ("SUMIF", "COUNTIF", "AVERAGEIF")
            r%v = conditional(name, a)
        case ("SUMPRODUCT")
            r%v = sumproduct(a)
        case ("VLOOKUP", "HLOOKUP")
            r = lookup(name == "VLOOKUP", a)
        case ("INDEX")
            r = index_of(a)
        case ("MATCH")
            r%v = match_of(a)
        case default
            r%v = error_value("#NAME?")
        end select
    contains
        logical function arity(lo, hi)
            integer, intent(in) :: lo, hi
            arity = n >= lo .and. n <= hi
            if (.not. arity) r%v = error_value("#VALUE!")
        end function arity

        subroutine num_arg(i, v)
            !! Argument i as a number; on an error r holds it and e is set.
            integer, intent(in) :: i
            real(dp), intent(out) :: v
            call to_number(scalar(b, a(i), sheet, 0, 0), v, e)
            if (len(e) > 0) r%v = error_value(e)
        end subroutine num_arg

        function merge_num(v, ok, err) result(w)
            real(dp), intent(in) :: v
            logical, intent(in) :: ok
            character(*), intent(in) :: err
            type(value_t) :: w
            if (ok) then
                w = number_value(v)
            else
                w = error_value(err)
            end if
        end function merge_num

        recursive subroutine numbers(args, out, err)
            !! The numbers of the arguments: those in ranges (texts, truth
            !! values and blanks skipped), and given ones (texts read as
            !! numbers); the first error found.
            type(arg_t), intent(in) :: args(:)
            real(dp), allocatable, intent(out) :: out(:)
            character(len=:), allocatable, intent(out) :: err
            integer :: i, rr, cc, m
            type(value_t) :: v
            real(dp) :: p
            allocate (out(64))
            m = 0
            err = ""
            do i = 1, size(args)
                if (args(i)%range) then
                    do rr = args(i)%r1, min(args(i)%r2, last_row(args(i)%sheet))
                        do cc = args(i)%c1, min(args(i)%c2, last_col(args(i)%sheet))
                            v = cell_value(b, args(i)%sheet, rr, cc)
                            if (v%kind == V_ERROR) then
                                err = v%text
                                return
                            end if
                            if (v%kind /= V_NUMBER) cycle
                            call push_real(out, m, v%num)
                        end do
                    end do
                else
                    v = args(i)%v
                    if (v%kind == V_EMPTY) cycle
                    call to_number(v, p, err)
                    if (len(err) > 0) return
                    call push_real(out, m, p)
                end if
            end do
            out = out(:m)
        end subroutine numbers

        integer function last_row(sh)
            integer, intent(in) :: sh
            integer :: cols
            call sheet_extent(b%sheets(sh), last_row, cols)
        end function last_row

        integer function last_col(sh)
            integer, intent(in) :: sh
            integer :: rows
            call sheet_extent(b%sheets(sh), rows, last_col)
        end function last_col

        recursive subroutine count_values(x0, nonblank, cnt)
            type(arg_t), intent(in) :: x0
            logical, intent(in) :: nonblank
            integer, intent(inout) :: cnt
            integer :: rr, cc
            type(value_t) :: v
            if (.not. x0%range) then
                if ((x0%v%kind /= V_EMPTY) .eqv. nonblank) cnt = cnt + 1
                return
            end if
            if (nonblank) then
                do rr = x0%r1, min(x0%r2, last_row(x0%sheet))
                    do cc = x0%c1, min(x0%c2, last_col(x0%sheet))
                        v = cell_value(b, x0%sheet, rr, cc)
                        if (v%kind /= V_EMPTY) cnt = cnt + 1
                    end do
                end do
            else
                do rr = x0%r1, x0%r2
                    do cc = x0%c1, x0%c2
                        v = cell_value(b, x0%sheet, rr, cc)
                        if (v%kind == V_EMPTY) cnt = cnt + 1
                        if (v%kind == V_TEXT) then
                            if (len(v%text) == 0) cnt = cnt + 1
                        end if
                    end do
                end do
            end if
        end subroutine count_values

        recursive subroutine truths(x0, cnt, err)
            !! TRUE counted as 1 and FALSE as 1000000 into cnt.
            type(arg_t), intent(in) :: x0
            integer, intent(inout) :: cnt
            character(len=:), allocatable, intent(out) :: err
            integer :: rr, cc
            type(value_t) :: v
            logical :: tv
            err = ""
            if (.not. x0%range) then
                call to_bool(x0%v, tv, err)
                if (len(err) > 0) return
                cnt = cnt + merge(1, 1000000, tv)
                return
            end if
            do rr = x0%r1, min(x0%r2, last_row(x0%sheet))
                do cc = x0%c1, min(x0%c2, last_col(x0%sheet))
                    v = cell_value(b, x0%sheet, rr, cc)
                    if (v%kind == V_ERROR) then
                        err = v%text
                        return
                    end if
                    if (v%kind /= V_NUMBER .and. v%kind /= V_BOOL) cycle
                    call to_bool(v, tv, err)
                    cnt = cnt + merge(1, 1000000, tv)
                end do
            end do
        end subroutine truths

        recursive subroutine join_range(x0, s0, err)
            type(arg_t), intent(in) :: x0
            character(len=:), allocatable, intent(inout) :: s0
            character(len=:), allocatable, intent(out) :: err
            integer :: rr, cc
            err = ""
            do rr = x0%r1, min(x0%r2, last_row(x0%sheet))
                do cc = x0%c1, min(x0%c2, last_col(x0%sheet))
                    s0 = s0 // to_text(cell_value(b, x0%sheet, rr, cc))
                end do
            end do
        end subroutine join_range

        recursive function conditional(fn, args) result(v)
            !! SUMIF, COUNTIF and AVERAGEIF over the cells meeting a criterion.
            character(*), intent(in) :: fn
            type(arg_t), intent(in) :: args(:)
            type(value_t) :: v, c, crit, val
            integer :: rr, cc, hits, need
            real(dp) :: total
            type(arg_t) :: over
            need = merge(2, 3, fn == "COUNTIF")
            if (size(args) < 2 .or. size(args) > 3 .or. .not. args(1)%range) then
                v = error_value("#VALUE!")
                return
            end if
            crit = scalar(b, args(2), sheet, 0, 0)
            over = args(1)
            if (size(args) == 3 .and. fn /= "COUNTIF") then
                over = args(3)
                if (.not. over%range) then
                    v = error_value("#VALUE!")
                    return
                end if
            end if
            hits = 0
            total = 0.0_dp
            do rr = args(1)%r1, min(args(1)%r2, last_row(args(1)%sheet))
                do cc = args(1)%c1, min(args(1)%c2, last_col(args(1)%sheet))
                    c = cell_value(b, args(1)%sheet, rr, cc)
                    if (.not. meets(c, crit)) cycle
                    if (fn == "COUNTIF") then
                        hits = hits + 1
                        cycle
                    end if
                    val = cell_value(b, over%sheet, over%r1 + rr - args(1)%r1, over%c1 + cc - args(1)%c1)
                    if (val%kind /= V_NUMBER) cycle
                    hits = hits + 1
                    total = total + val%num
                end do
            end do
            select case (fn)
            case ("COUNTIF"); v = number_value(real(hits, dp))
            case ("SUMIF"); v = number_value(total)
            case default
                if (hits == 0) then
                    v = error_value("#DIV/0!")
                else
                    v = number_value(total / hits)
                end if
            end select
        end function conditional

        recursive function sumproduct(args) result(v)
            type(arg_t), intent(in) :: args(:)
            type(value_t) :: v, w
            integer :: i, rr, cc, rows, cols
            real(dp) :: total, p
            if (size(args) == 0) then
                v = error_value("#VALUE!")
                return
            end if
            do i = 1, size(args)
                if (.not. args(i)%range) then
                    v = error_value("#VALUE!")
                    return
                end if
            end do
            rows = args(1)%r2 - args(1)%r1
            cols = args(1)%c2 - args(1)%c1
            do i = 2, size(args)
                if (args(i)%r2 - args(i)%r1 /= rows .or. args(i)%c2 - args(i)%c1 /= cols) then
                    v = error_value("#VALUE!")
                    return
                end if
            end do
            total = 0.0_dp
            do rr = 0, rows
                do cc = 0, cols
                    p = 1.0_dp
                    do i = 1, size(args)
                        w = cell_value(b, args(i)%sheet, args(i)%r1 + rr, args(i)%c1 + cc)
                        if (w%kind == V_ERROR) then
                            v = w
                            return
                        end if
                        if (w%kind == V_NUMBER) then
                            p = p * w%num
                        else
                            p = 0.0_dp
                        end if
                    end do
                    total = total + p
                end do
            end do
            v = number_value(total)
        end function sumproduct

        recursive function lookup(vertical, args) result(res)
            !! VLOOKUP and HLOOKUP: the key in the table's first column
            !! (row), exactly or the last not above it in sorted data.
            logical, intent(in) :: vertical
            type(arg_t), intent(in) :: args(:)
            type(arg_t) :: res
            type(value_t) :: key, v
            real(dp) :: col
            logical :: approx
            integer :: i, hit, last, c
            character(len=:), allocatable :: err
            if (size(args) < 3 .or. size(args) > 4 .or. .not. args(2)%range) then
                res%v = error_value("#VALUE!")
                return
            end if
            key = scalar(b, args(1), sheet, 0, 0)
            if (is_error(key)) then
                res%v = key
                return
            end if
            call to_number(scalar(b, args(3), sheet, 0, 0), col, err)
            if (len(err) > 0) then
                res%v = error_value(err)
                return
            end if
            approx = .true.
            if (size(args) == 4) then
                call to_bool(scalar(b, args(4), sheet, 0, 0), approx, err)
                if (len(err) > 0) then
                    res%v = error_value(err)
                    return
                end if
            end if
            associate (t => args(2))
                if (vertical) then
                    last = min(t%r2, last_row(t%sheet))
                    if (int(col) < 1 .or. int(col) > t%c2 - t%c1 + 1) then
                        res%v = error_value("#REF!")
                        return
                    end if
                else
                    last = min(t%c2, last_col(t%sheet))
                    if (int(col) < 1 .or. int(col) > t%r2 - t%r1 + 1) then
                        res%v = error_value("#REF!")
                        return
                    end if
                end if
                hit = 0
                do i = merge(t%r1, t%c1, vertical), last
                    if (vertical) then
                        v = cell_value(b, t%sheet, i, t%c1)
                    else
                        v = cell_value(b, t%sheet, t%r1, i)
                    end if
                    if (v%kind == V_EMPTY) cycle
                    c = compare_values(v, key)
                    if (c == 0 .and. (v%kind == key%kind .or. key%kind == V_EMPTY)) then
                        hit = i
                        exit
                    end if
                    if (approx) then
                        if (c < 0 .and. v%kind == key%kind) then
                            hit = i
                        else if (c > 0 .and. v%kind == key%kind) then
                            exit
                        end if
                    end if
                end do
                if (hit == 0) then
                    res%v = error_value("#N/A")
                else if (vertical) then
                    res%v = cell_value(b, t%sheet, hit, t%c1 + int(col) - 1)
                else
                    res%v = cell_value(b, t%sheet, t%r1 + int(col) - 1, hit)
                end if
            end associate
        end function lookup

        recursive function index_of(args) result(res)
            !! INDEX(range, row, column): the cell there (one row or column
            !! needs one number).
            type(arg_t), intent(in) :: args(:)
            type(arg_t) :: res
            real(dp) :: rr, cc
            character(len=:), allocatable :: err
            if (size(args) < 2 .or. size(args) > 3 .or. .not. args(1)%range) then
                res%v = error_value("#VALUE!")
                return
            end if
            call to_number(scalar(b, args(2), sheet, 0, 0), rr, err)
            cc = 0.0_dp
            if (size(args) == 3 .and. len(err) == 0) call to_number(scalar(b, args(3), sheet, 0, 0), cc, err)
            if (len(err) > 0) then
                res%v = error_value(err)
                return
            end if
            associate (t => args(1))
                if (size(args) == 2) then
                    if (t%r1 == t%r2) then
                        cc = rr
                        rr = 1.0_dp
                    else
                        cc = 1.0_dp
                    end if
                end if
                if (int(rr) < 1 .or. int(rr) > t%r2 - t%r1 + 1 .or. int(cc) < 1 .or. int(cc) > t%c2 - t%c1 + 1) then
                    res%v = error_value("#REF!")
                    return
                end if
                res%range = .true.
                res%sheet = t%sheet
                res%r1 = t%r1 + int(rr) - 1
                res%r2 = res%r1
                res%c1 = t%c1 + int(cc) - 1
                res%c2 = res%c1
            end associate
        end function index_of

        recursive function match_of(args) result(v)
            !! MATCH(key, range, type): the key's place, exactly (0), the
            !! last not above it (1, sorted ascending) or not below it (-1).
            type(arg_t), intent(in) :: args(:)
            type(value_t) :: v, key, w
            real(dp) :: mtype
            integer :: i, n0, hit, c
            character(len=:), allocatable :: err
            if (size(args) < 2 .or. size(args) > 3 .or. .not. args(2)%range) then
                v = error_value("#VALUE!")
                return
            end if
            key = scalar(b, args(1), sheet, 0, 0)
            mtype = 1.0_dp
            if (size(args) == 3) call to_number(scalar(b, args(3), sheet, 0, 0), mtype, err)
            associate (t => args(2))
                n0 = max(t%r2 - t%r1, t%c2 - t%c1) + 1
                hit = 0
                do i = 1, n0
                    if (t%r1 == t%r2) then
                        w = cell_value(b, t%sheet, t%r1, t%c1 + i - 1)
                    else
                        w = cell_value(b, t%sheet, t%r1 + i - 1, t%c1)
                    end if
                    if (w%kind == V_EMPTY) cycle
                    c = compare_values(w, key)
                    if (mtype == 0.0_dp) then
                        if (c == 0) then
                            hit = i
                            exit
                        end if
                    else if (mtype > 0.0_dp) then
                        if (c <= 0) then
                            hit = i
                        else
                            exit
                        end if
                    else
                        if (c >= 0) then
                            hit = i
                        else
                            exit
                        end if
                    end if
                end do
            end associate
            if (hit == 0) then
                v = error_value("#N/A")
            else
                v = number_value(real(hit, dp))
            end if
        end function match_of
    end function apply

    subroutine push_real(out, m, val)
        !! val after the first m numbers of out, out grown as needed.
        real(dp), allocatable, intent(inout) :: out(:)
        integer, intent(inout) :: m
        real(dp), intent(in) :: val
        real(dp), allocatable :: grown(:)
        if (m == size(out)) then
            allocate (grown(2 * max(1, m)))
            grown(:m) = out(:m)
            call move_alloc(grown, out)
        end if
        m = m + 1
        out(m) = val
    end subroutine push_real

    logical function criterion_meets(c, criterion)
        !! Whether value c meets a criterion as COUNTIF and filters take
        !! it: a number or a text, which may start with =, <>, <, >, <= or
        !! >=, texts compared without regard to case, with * and ?.
        type(value_t), intent(in) :: c
        character(*), intent(in) :: criterion
        criterion_meets = meets(c, text_value(criterion))
    end function criterion_meets

    logical function meets(c, crit)
        !! Whether value c meets a criterion of COUNTIF and SUMIF: a value
        !! (equal; texts without regard to case, with * and ?), or a text
        !! starting with =, <>, <, >, <= or >= before a value.
        type(value_t), intent(in) :: c, crit
        character(len=:), allocatable :: s, op, rest
        type(value_t) :: target
        real(dp) :: x
        integer :: cmp
        meets = .false.
        if (crit%kind /= V_TEXT) then
            if (c%kind == V_EMPTY) return
            meets = compare_values(c, crit) == 0 .and. c%kind == crit%kind
            return
        end if
        s = crit%text
        op = "="
        if (len(s) >= 2) then
            if (s(1:2) == "<>" .or. s(1:2) == "<=" .or. s(1:2) == ">=") then
                op = s(1:2)
                s = s(3:)
            else if (s(1:1) == "<" .or. s(1:1) == ">" .or. s(1:1) == "=") then
                op = s(1:1)
                s = s(2:)
            end if
        else if (len(s) == 1) then
            if (s == "<" .or. s == ">" .or. s == "=") then
                op = s
                s = ""
            end if
        end if
        rest = s
        if (reads_as_number(rest, x)) then
            target = number_value(x)
        else
            target = text_value(rest)
        end if
        if (target%kind == V_TEXT .and. (op == "=" .or. op == "<>")) then
            if (c%kind == V_EMPTY .and. len(rest) == 0) then
                meets = op == "="
                return
            end if
            meets = wildcard(upper(to_text(c)), upper(rest)) .and. c%kind /= V_EMPTY
            if (c%kind == V_NUMBER) meets = .false.
            if (op == "<>") meets = .not. meets
            return
        end if
        if (c%kind == V_EMPTY) then
            meets = op == "<>"
            return
        end if
        if ((c%kind == V_NUMBER) .neqv. (target%kind == V_NUMBER)) then
            meets = op == "<>"
            return
        end if
        cmp = compare_values(c, target)
        select case (op)
        case ("="); meets = cmp == 0
        case ("<>"); meets = cmp /= 0
        case ("<"); meets = cmp < 0
        case (">"); meets = cmp > 0
        case ("<="); meets = cmp <= 0
        case (">="); meets = cmp >= 0
        end select
    end function meets

    recursive logical function wildcard(s, p) result(ok)
        !! Whether s matches pattern p: * any run, ? any character, ~ quotes.
        character(*), intent(in) :: s, p
        integer :: k
        if (len(p) == 0) then
            ok = len(s) == 0
            return
        end if
        select case (p(1:1))
        case ("*")
            do k = 1, len(s) + 1
                if (wildcard(s(k:), p(2:))) then
                    ok = .true.
                    return
                end if
            end do
            ok = .false.
        case ("?")
            ok = len(s) > 0
            if (ok) ok = wildcard(s(2:), p(2:))
        case ("~")
            if (len(p) >= 2) then
                ok = len(s) > 0
                if (ok) ok = s(1:1) == p(2:2) .and. wildcard(s(2:), p(3:))
            else
                ok = s == p
            end if
        case default
            ok = len(s) > 0
            if (ok) ok = s(1:1) == p(1:1) .and. wildcard(s(2:), p(2:))
        end select
    end function wildcard

    subroutine sort(x)
        real(dp), intent(inout) :: x(:)
        integer :: i, j
        real(dp) :: t
        do i = 2, size(x)
            t = x(i)
            j = i - 1
            do while (j >= 1)
                if (x(j) <= t) exit
                x(j + 1) = x(j)
                j = j - 1
            end do
            x(j + 1) = t
        end do
    end subroutine sort

    integer function chars(s)
        !! The characters of UTF-8 text s.
        character(*), intent(in) :: s
        integer :: k
        chars = 0
        do k = 1, len(s)
            if (iand(iachar(s(k:k)), 192) /= 128) chars = chars + 1
        end do
    end function chars

    function squeeze(s) result(t)
        !! Leading and trailing blanks dropped, inner runs of blanks one.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            if (s(k:k) == " ") then
                if (len(t) == 0) cycle
                if (t(len(t):) == " ") cycle
            end if
            t = t // s(k:k)
        end do
        if (len(t) > 0) then
            if (t(len(t):) == " ") t = t(:len(t) - 1)
        end if
    end function squeeze

    function proper(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        logical :: start
        t = lower(s)
        start = .true.
        do k = 1, len(t)
            if (t(k:k) >= "a" .and. t(k:k) <= "z") then
                if (start) t(k:k) = achar(iachar(t(k:k)) - 32)
                start = .false.
            else
                start = .not. (t(k:k) >= "0" .and. t(k:k) <= "9")
            end if
        end do
    end function proper

    function replaced(s, old, new) result(t)
        character(*), intent(in) :: s, old, new
        character(len=:), allocatable :: t
        integer :: k, j
        if (len(old) == 0) then
            t = s
            return
        end if
        t = ""
        k = 1
        do
            j = index(s(k:), old)
            if (j == 0) exit
            t = t // s(k:k + j - 2) // new
            k = k + j - 1 + len(old)
        end do
        t = t // s(k:)
    end function replaced

    pure function upper(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "a" .and. s(k:k) <= "z") u(k:k) = achar(iachar(s(k:k)) - 32)
        end do
    end function upper

    pure function lower(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "A" .and. s(k:k) <= "Z") u(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower
end module fortsheet_calc
