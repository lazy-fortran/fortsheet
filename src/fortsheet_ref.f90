module fortsheet_ref
    !! A1 references: column letters and row numbers, with $ fixing either.
    implicit none
    private
    public :: column_name, column_number, cell_name, parse_cell

contains

    function column_name(col) result(s)
        !! 1 as A, 27 as AA.
        integer, intent(in) :: col
        character(len=:), allocatable :: s
        integer :: c
        s = ""
        c = col
        do while (c > 0)
            s = achar(iachar("A") + modulo(c - 1, 26)) // s
            c = (c - 1) / 26
        end do
    end function column_name

    integer function column_number(letters) result(col)
        !! A as 1, AA as 27; 0 if not letters.
        character(*), intent(in) :: letters
        integer :: k, c
        col = 0
        do k = 1, len(letters)
            c = iachar(letters(k:k))
            if (c >= iachar("a") .and. c <= iachar("z")) c = c - 32
            if (c < iachar("A") .or. c > iachar("Z")) then
                col = 0
                return
            end if
            col = col * 26 + c - iachar("A") + 1
        end do
    end function column_number

    function cell_name(row, col) result(s)
        integer, intent(in) :: row, col
        character(len=:), allocatable :: s
        character(len=12) :: t
        write (t, '(i0)') row
        s = column_name(col) // trim(t)
    end function cell_name

    logical function parse_cell(text, row, col, fixed_row, fixed_col) result(ok)
        !! text as a cell reference such as B7 or $B$7.
        character(*), intent(in) :: text
        integer, intent(out) :: row, col
        logical, intent(out), optional :: fixed_row, fixed_col
        integer :: k, j, ios
        logical :: fr, fc
        ok = .false.
        row = 0
        col = 0
        k = 1
        fc = .false.
        fr = .false.
        if (len(text) == 0) return
        if (text(1:1) == "$") then
            fc = .true.
            k = 2
        end if
        j = k
        do while (j <= len(text))
            if (index("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz", text(j:j)) == 0) exit
            j = j + 1
        end do
        if (j == k .or. j - k > 3) return
        col = column_number(text(k:j - 1))
        if (j <= len(text)) then
            if (text(j:j) == "$") then
                fr = .true.
                j = j + 1
            end if
        end if
        if (j > len(text)) return
        if (verify(text(j:), "0123456789") /= 0) return
        read (text(j:), *, iostat=ios) row
        if (ios /= 0 .or. row < 1 .or. col < 1) return
        if (present(fixed_row)) fixed_row = fr
        if (present(fixed_col)) fixed_col = fc
        ok = .true.
    end function parse_cell
end module fortsheet_ref
