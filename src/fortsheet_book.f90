module fortsheet_book
    !! Workbooks of sheets whose cells are kept sparsely: only cells with a
    !! value or a formula exist, found by their row and column through a
    !! hash table. A cell holds its value (a formula's last result), its
    !! formula without the leading = ("" for a constant) and its number
    !! format.
    use fortsheet_value
    implicit none
    private

    ! the largest sheet: Excel's 1048576 rows by 16384 columns
    integer, parameter, public :: MAX_ROW = 1048576, MAX_COL = 16384

    type, public :: cell_t
        integer :: row = 0, col = 0
        type(value_t) :: value
        character(len=:), allocatable :: formula
        character(len=:), allocatable :: format
    end type cell_t

    type, public :: sheet_t
        character(len=:), allocatable :: name
        type(cell_t), allocatable :: cells(:)
        integer :: n = 0
        ! open addressing: slot -> cell index (0 empty)
        integer, allocatable :: slots(:)
    end type sheet_t

    type, public :: book_t
        type(sheet_t), allocatable :: sheets(:)
    end type book_t

    public :: book_add_sheet, book_sheet, sheet_find, sheet_cell, sheet_set_value, sheet_set_formula, &
        sheet_value, sheet_clear, sheet_extent

contains

    integer function book_add_sheet(b, name) result(k)
        !! A new empty sheet `name` after the others; its index.
        type(book_t), intent(inout) :: b
        character(*), intent(in) :: name
        type(sheet_t), allocatable :: grown(:)
        integer :: j
        if (.not. allocated(b%sheets)) allocate (b%sheets(0))
        allocate (grown(size(b%sheets) + 1))
        do j = 1, size(b%sheets)
            call move_sheet(b%sheets(j), grown(j))
        end do
        call move_alloc(grown, b%sheets)
        k = size(b%sheets)
        b%sheets(k)%name = name
        allocate (b%sheets(k)%cells(16), b%sheets(k)%slots(64))
        b%sheets(k)%slots = 0
    end function book_add_sheet

    subroutine move_sheet(a, b)
        type(sheet_t), intent(inout) :: a
        type(sheet_t), intent(out) :: b
        call move_alloc(a%name, b%name)
        call move_alloc(a%cells, b%cells)
        call move_alloc(a%slots, b%slots)
        b%n = a%n
    end subroutine move_sheet

    integer function book_sheet(b, name) result(k)
        !! The sheet named `name` (case-insensitive), 0 for none.
        type(book_t), intent(in) :: b
        character(*), intent(in) :: name
        do k = 1, size(b%sheets)
            if (lower(b%sheets(k)%name) == lower(name)) return
        end do
        k = 0
    end function book_sheet

    pure integer function slot_of(s, row, col) result(h)
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        integer(8) :: key
        key = int(row, 8) * 40503_8 + int(col, 8) * 2654435761_8
        h = int(modulo(key, int(size(s%slots), 8))) + 1
    end function slot_of

    integer function sheet_find(s, row, col) result(k)
        !! The index of cell (row, col) in s%cells, 0 if it does not exist.
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        integer :: h
        k = 0
        if (.not. allocated(s%slots)) return
        h = slot_of(s, row, col)
        do
            if (s%slots(h) == 0) return
            if (s%cells(s%slots(h))%row == row .and. s%cells(s%slots(h))%col == col) then
                k = s%slots(h)
                return
            end if
            h = modulo(h, size(s%slots)) + 1
        end do
    end function sheet_find

    integer function sheet_cell(s, row, col) result(k)
        !! The index of cell (row, col), made when it does not exist yet.
        type(sheet_t), intent(inout) :: s
        integer, intent(in) :: row, col
        type(cell_t), allocatable :: grown(:)
        integer :: h, j
        k = sheet_find(s, row, col)
        if (k > 0) return
        if (s%n == size(s%cells)) then
            allocate (grown(2 * s%n))
            do j = 1, s%n
                call move_cell(s%cells(j), grown(j))
            end do
            call move_alloc(grown, s%cells)
        end if
        if (2 * (s%n + 1) > size(s%slots)) call rehash(s, 4 * size(s%slots))
        s%n = s%n + 1
        k = s%n
        s%cells(k)%row = row
        s%cells(k)%col = col
        s%cells(k)%value = empty_value()
        s%cells(k)%formula = ""
        s%cells(k)%format = ""
        h = slot_of(s, row, col)
        do while (s%slots(h) /= 0)
            h = modulo(h, size(s%slots)) + 1
        end do
        s%slots(h) = k
    end function sheet_cell

    subroutine move_cell(a, b)
        type(cell_t), intent(inout) :: a
        type(cell_t), intent(out) :: b
        b%row = a%row
        b%col = a%col
        b%value%kind = a%value%kind
        b%value%num = a%value%num
        b%value%bool = a%value%bool
        if (allocated(a%value%text)) call move_alloc(a%value%text, b%value%text)
        if (allocated(a%formula)) call move_alloc(a%formula, b%formula)
        if (allocated(a%format)) call move_alloc(a%format, b%format)
    end subroutine move_cell

    subroutine rehash(s, n)
        type(sheet_t), intent(inout) :: s
        integer, intent(in) :: n
        integer :: j, h
        deallocate (s%slots)
        allocate (s%slots(n))
        s%slots = 0
        do j = 1, s%n
            h = slot_of(s, s%cells(j)%row, s%cells(j)%col)
            do while (s%slots(h) /= 0)
                h = modulo(h, size(s%slots)) + 1
            end do
            s%slots(h) = j
        end do
    end subroutine rehash

    subroutine sheet_set_value(s, row, col, v)
        !! Cell (row, col) holds the constant v (its formula dropped).
        type(sheet_t), intent(inout) :: s
        integer, intent(in) :: row, col
        type(value_t), intent(in) :: v
        integer :: k
        k = sheet_cell(s, row, col)
        s%cells(k)%value = v
        s%cells(k)%formula = ""
    end subroutine sheet_set_value

    subroutine sheet_set_formula(s, row, col, formula)
        !! Cell (row, col) holds `formula` (without its =); its value waits
        !! for the next calculation.
        type(sheet_t), intent(inout) :: s
        integer, intent(in) :: row, col
        character(*), intent(in) :: formula
        integer :: k
        k = sheet_cell(s, row, col)
        s%cells(k)%formula = formula
        s%cells(k)%value = empty_value()
    end subroutine sheet_set_formula

    function sheet_value(s, row, col) result(v)
        !! Cell (row, col)'s value, empty where there is no cell.
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: row, col
        type(value_t) :: v
        integer :: k
        k = sheet_find(s, row, col)
        if (k == 0) then
            v = empty_value()
        else
            v = s%cells(k)%value
        end if
    end function sheet_value

    subroutine sheet_clear(s, row, col)
        !! Cell (row, col) emptied.
        type(sheet_t), intent(inout) :: s
        integer, intent(in) :: row, col
        integer :: k
        k = sheet_find(s, row, col)
        if (k == 0) return
        s%cells(k)%value = empty_value()
        s%cells(k)%formula = ""
    end subroutine sheet_clear

    subroutine sheet_extent(s, rows, cols)
        !! The last row and column holding anything.
        type(sheet_t), intent(in) :: s
        integer, intent(out) :: rows, cols
        integer :: j
        rows = 0
        cols = 0
        do j = 1, s%n
            if (s%cells(j)%value%kind == V_EMPTY .and. len(s%cells(j)%formula) == 0) cycle
            rows = max(rows, s%cells(j)%row)
            cols = max(cols, s%cells(j)%col)
        end do
    end subroutine sheet_extent

    pure function lower(s) result(u)
        character(*), intent(in) :: s
        character(len=len(s)) :: u
        integer :: k
        u = s
        do k = 1, len(s)
            if (s(k:k) >= "A" .and. s(k:k) <= "Z") u(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower
end module fortsheet_book
