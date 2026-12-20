module fortsheet_csv
    !! Comma-separated values (RFC 4180): fields in double quotes may hold
    !! the separator, doubled quotes and line breaks. Read into a sheet,
    !! numbers become numbers, texts starting with = formulas where asked,
    !! the rest texts; written back from a sheet's values.
    use fortsheet_value
    use fortsheet_book
    implicit none
    private
    public :: csv_read, csv_write

contains

    subroutine csv_read(text, s, separator, formulas)
        !! The rows of `text` into sheet s from A1.
        character(*), intent(in) :: text
        type(sheet_t), intent(inout) :: s
        character, intent(in), optional :: separator
        logical, intent(in), optional :: formulas
        character :: sep
        logical :: keep_formulas, quoted
        character(len=:), allocatable :: field
        integer :: i, row, col, n
        real(dp) :: x
        sep = ","
        if (present(separator)) sep = separator
        keep_formulas = .false.
        if (present(formulas)) keep_formulas = formulas
        n = len(text)
        i = 1
        row = 1
        col = 1
        if (n == 0) return
        do
            call next_field(field, quoted)
            if (len(field) > 0 .or. quoted) then
                if (.not. quoted .and. reads_as_number(field, x)) then
                    call sheet_set_value(s, row, col, number_value(x))
                else if (.not. quoted .and. keep_formulas .and. len(field) > 1 .and. field(1:1) == "=") then
                    call sheet_set_formula(s, row, col, field(2:))
                else
                    call sheet_set_value(s, row, col, text_value(field))
                end if
            end if
            if (i > n) exit
            if (text(i:i) == sep) then
                col = col + 1
                i = i + 1
                cycle
            end if
            ! a line ends: CR LF, LF or CR
            if (text(i:i) == achar(13)) i = i + 1
            if (i <= n) then
                if (text(i:i) == achar(10)) i = i + 1
            end if
            if (i > n) exit
            row = row + 1
            col = 1
        end do
    contains
        subroutine next_field(f, q)
            character(len=:), allocatable, intent(out) :: f
            logical, intent(out) :: q
            integer :: start
            f = ""
            q = .false.
            if (i > n) return
            if (text(i:i) == '"') then
                q = .true.
                i = i + 1
                start = i
                do while (i <= n)
                    if (text(i:i) == '"') then
                        if (i < n) then
                            if (text(i + 1:i + 1) == '"') then
                                f = f // text(start:i)
                                i = i + 2
                                start = i
                                cycle
                            end if
                        end if
                        f = f // text(start:i - 1)
                        i = i + 1
                        exit
                    end if
                    i = i + 1
                end do
                if (i > n .and. start <= n .and. text(n:n) /= '"') f = f // text(start:n)
                ! anything after the closing quote up to the separator
                do while (i <= n)
                    if (text(i:i) == sep .or. text(i:i) == achar(10) .or. text(i:i) == achar(13)) exit
                    f = f // text(i:i)
                    i = i + 1
                end do
            else
                start = i
                do while (i <= n)
                    if (text(i:i) == sep .or. text(i:i) == achar(10) .or. text(i:i) == achar(13)) exit
                    i = i + 1
                end do
                f = text(start:i - 1)
            end if
        end subroutine next_field
    end subroutine csv_read

    function csv_write(s, separator) result(text)
        !! Sheet s's values from A1 to its last row and column, one line a
        !! row ended by LF, fields quoted where they hold the separator, a
        !! quote or a line break.
        type(sheet_t), intent(in) :: s
        character, intent(in), optional :: separator
        character(len=:), allocatable :: text, f
        character :: sep
        integer :: rows, cols, r, c, k
        type(value_t) :: v
        sep = ","
        if (present(separator)) sep = separator
        call sheet_extent(s, rows, cols)
        text = ""
        do r = 1, rows
            do c = 1, cols
                if (c > 1) text = text // sep
                v = sheet_value(s, r, c)
                f = to_text(v)
                if (scan(f, sep // '"' // achar(10) // achar(13)) > 0) then
                    k = 1
                    do while (k <= len(f))
                        if (f(k:k) == '"') then
                            f = f(:k) // '"' // f(k + 1:)
                            k = k + 1
                        end if
                        k = k + 1
                    end do
                    f = '"' // f // '"'
                end if
                text = text // f
            end do
            text = text // achar(10)
        end do
    end function csv_write
end module fortsheet_csv
