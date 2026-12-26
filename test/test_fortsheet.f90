program test_fortsheet
    !! CSV round trips, formulas and their calculation, recalculation of
    !! only the dependents after an edit, and, where LibreOffice is
    !! installed, the same formulas calculated by it.
    use fortsheet
    implicit none

    integer :: failures = 0, checks = 0
    ! the workbook and sheet check_formulas fills and reads
    type(book_t) :: fb
    integer :: fs

    call check_csv()
    call check_formulas()
    call check_recalculation()
    call check_criteria()
    call check_libreoffice()
    print '(a, i0, a, i0, a)', "fortsheet: ", checks, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checks = checks + 1
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    subroutine check_csv()
        !! Quoted fields with the separator, doubled quotes, a line break
        !! and UTF-8 come back unchanged; numbers are numbers.
        type(book_t) :: b
        type(value_t) :: v
        integer :: k
        character(len=:), allocatable :: text
        text = 'name,amount,note' // achar(10) // '"Smith, J.",12.5,"said ""hi""' // achar(10) // &
            'twice"' // achar(10) // 'Müller,-3,plain' // achar(10)
        k = book_add_sheet(b, "Sheet1")
        call csv_read(text, b%sheets(k))
        call check(to_text(sheet_value(b%sheets(k), 2, 1)) == "Smith, J.", "a quoted field keeps its comma")
        v = sheet_value(b%sheets(k), 2, 2)
        call check(v%kind == V_NUMBER .and. v%num == 12.5d0, "a number read as a number")
        call check(to_text(sheet_value(b%sheets(k), 2, 3)) == 'said "hi"' // achar(10) // 'twice', &
            "doubled quotes and a line break inside quotes")
        call check(to_text(sheet_value(b%sheets(k), 3, 1)) == "Müller", "UTF-8 kept")
        call check(csv_write(b%sheets(k)) == text, "written back unchanged")
    end subroutine check_csv

    subroutine check_formulas()
        !! A sheet of numbers and texts with formulas of every kind.
        integer :: t
        fs = book_add_sheet(fb, "Data")
        t = book_add_sheet(fb, "Other sheet")
        call put(fs, "A1", "3")
        call put(fs, "A2", "4")
        call put(fs, "A3", "5")
        call put(fs, "A4", "x")
        call put(fs, "B1", "apple")
        call put(fs, "B2", "pear")
        call put(fs, "B3", "plum")
        call put(fs, "C1", "=SUM(A1:A4)")
        call put(fs, "C2", "=AVERAGE(A1:A3)")
        call put(fs, "C3", "=-2^2+A1*A2/2")
        call put(fs, "C4", "=IF(A1>2,""big"",""small"")&""!""")
        call put(fs, "C5", "=1/0")
        call put(fs, "C6", "=IFERROR(1/0,""none"")")
        call put(fs, "C7", "=VLOOKUP(4,A1:B3,2,FALSE)")
        call put(fs, "C8", "=COUNTIF(A1:A3,"">3"")")
        call put(fs, "C9", "=SUMIF(B1:B3,""p*"",A1:A3)")
        call put(fs, "C10", "=INDEX(B1:B3,MATCH(5,A1:A3,0))")
        call put(fs, "C11", "=C12+1")
        call put(fs, "C12", "=C11+1")
        call put(fs, "C13", "='Other sheet'!A1*2")
        call put(fs, "C14", "=ROUND(2.345,2)+MOD(-7,3)")
        call put(fs, "C15", "=LEFT(B1,3)&UPPER(MID(B2,2,2))&LEN(B3)")
        call put(fs, "C16", "=AND(A1>1,A2<5)+OR(FALSE,A3=6)")
        call put(fs, "C17", "=A4+1")
        call put(fs, "C18", "=MEDIAN(A1:A3,10)")
        call put(fs, "C19", "=SUMPRODUCT(A1:A3,A1:A3)")
        call put(fs, "C20", "=nosuch(1)")
        call put(t, "A1", "21")
        call book_calculate(fb)
        call num("C1", 12.0d0, "SUM skips the text in its range")
        call num("C2", 4.0d0, "AVERAGE")
        call num("C3", 10.0d0, "a leading minus binds before ^, then * and /")
        call txt("C4", "big!", "IF and joining")
        call err("C5", "#DIV/0!", "division by zero")
        call txt("C6", "none", "IFERROR")
        call txt("C7", "pear", "VLOOKUP exact")
        call num("C8", 2.0d0, "COUNTIF with a comparison")
        call num("C9", 9.0d0, "SUMIF with a wildcard")
        call txt("C10", "plum", "INDEX and MATCH")
        call err("C11", "#CIRC!", "a cycle reported")
        call num("C13", 42.0d0, "a quoted sheet's cell")
        call num("C14", 4.35d0, "ROUND and MOD with Excel's sign")
        call txt("C15", "appEA4", "texts")
        call num("C16", 1.0d0, "AND and OR as numbers")
        call err("C17", "#VALUE!", "a text in arithmetic")
        call num("C18", 4.5d0, "MEDIAN of a range and a number")
        call num("C19", 50.0d0, "SUMPRODUCT")
        call err("C20", "#NAME?", "an unknown function")
    end subroutine check_formulas

    subroutine put(sh, ref, entry)
        integer, intent(in) :: sh
        character(*), intent(in) :: ref, entry
        integer :: r, c
        logical :: ok
        ok = parse_cell(ref, r, c)
        if (entry(1:1) == "=") then
            call sheet_set_formula(fb%sheets(sh), r, c, entry(2:))
        else
            call book_set(fb, sh, r, c, entry)
        end if
    end subroutine put

    subroutine num(ref, x, what)
        character(*), intent(in) :: ref, what
        double precision, intent(in) :: x
        type(value_t) :: v
        integer :: r, c
        logical :: ok
        ok = parse_cell(ref, r, c)
        v = sheet_value(fb%sheets(fs), r, c)
        call check(v%kind == V_NUMBER .and. abs(v%num - x) < 1.0d-9, what // ": " // to_text(v))
    end subroutine num

    subroutine txt(ref, x, what)
        character(*), intent(in) :: ref, x, what
        type(value_t) :: v
        integer :: r, c
        logical :: ok
        ok = parse_cell(ref, r, c)
        v = sheet_value(fb%sheets(fs), r, c)
        call check(v%kind == V_TEXT .and. to_text(v) == x, what // ": " // to_text(v))
    end subroutine txt

    subroutine err(ref, code, what)
        character(*), intent(in) :: ref, code, what
        type(value_t) :: v
        integer :: r, c
        logical :: ok
        ok = parse_cell(ref, r, c)
        v = sheet_value(fb%sheets(fs), r, c)
        call check(v%kind == V_ERROR .and. v%text == code, what // ": " // to_text(v))
    end subroutine err

    subroutine check_criteria()
        !! Criteria as COUNTIF and filters take them.
        call check(criterion_meets(number_value(5d0), ">3") .and. .not. criterion_meets(number_value(2d0), ">3"), &
            "a comparison with a number")
        call check(criterion_meets(text_value("Apple"), "ap*") .and. .not. criterion_meets(text_value("pear"), "ap*"), &
            "a text with a wildcard, without regard to case")
        call check(criterion_meets(text_value("x"), "<>y") .and. criterion_meets(number_value(4d0), "4"), &
            "unequal texts, an equal number")
    end subroutine check_criteria

    subroutine check_recalculation()
        !! After an edit the cells depending on it, and theirs, change; a
        !! formula not depending on it is not calculated again (its value,
        !! changed behind the calculation's back, stays).
        type(book_t) :: b
        integer :: s, k
        s = book_add_sheet(b, "S")
        call book_set(b, s, 1, 1, "2")
        call book_set(b, s, 1, 2, "=A1*10")
        call book_set(b, s, 1, 3, "=B1+1")
        call book_set(b, s, 2, 1, "=5")
        call check(num_at(b, s, 1, 3) == 21.0d0, "a chain calculated as it is entered")
        k = sheet_find(b%sheets(s), 2, 1)
        b%sheets(s)%cells(k)%value = number_value(99.0d0)
        call book_set(b, s, 1, 1, "3")
        call check(num_at(b, s, 1, 2) == 30.0d0 .and. num_at(b, s, 1, 3) == 31.0d0, "the chain follows an edit")
        call check(num_at(b, s, 2, 1) == 99.0d0, "an unrelated formula left alone")
    end subroutine check_recalculation

    subroutine check_libreoffice()
        !! The same formulas in a flat OpenDocument sheet, calculated by
        !! LibreOffice headless and read back as CSV, agree with ours.
        character(*), parameter :: DATA(6) = [character(4) :: "3", "4", "5", "-2.5", "10", "0.1"]
        character(len=48), parameter :: EXCEL(14) = [character(len=48) :: &
            "SUM(A1:A6)", "AVERAGE(A1:A6)", "STDEV(A1:A6)", "MAX(A1:A6)-MIN(A1:A6)", &
            "ROUND(A6*A4,3)", "A2^0.5", "MOD(A4,A1)", "INT(A4)", "SUMPRODUCT(A1:A3,A1:A3)", &
            "COUNTIF(A1:A6,"">=4"")", "IF(A5>A1,A5/A1,0)", "LOG(A5)+LN(A1)", "ABS(A4)*PI()", "SQRT(A5)"]
        character(len=64), parameter :: OPEN(14) = [character(len=64) :: &
            "SUM([.A1:.A6])", "AVERAGE([.A1:.A6])", "STDEV([.A1:.A6])", "MAX([.A1:.A6])-MIN([.A1:.A6])", &
            "ROUND([.A6]*[.A4];3)", "[.A2]^0.5", "MOD([.A4];[.A1])", "INT([.A4])", &
            "SUMPRODUCT([.A1:.A3];[.A1:.A3])", "COUNTIF([.A1:.A6];"">=4"")", "IF([.A5]>[.A1];[.A5]/[.A1];0)", &
            "LOG([.A5])+LN([.A1])", "ABS([.A4])*PI()", "SQRT([.A5])"]
        type(book_t) :: b, lo
        character(len=:), allocatable :: dir, fods, csv
        character(len=1024) :: tmp
        integer :: s, l, k, ios, u, n
        integer :: exitstat
        double precision :: mine, theirs
        ! gfortran takes the 127 of a shell without soffice for a command that did not run.
        call execute_command_line("command -v soffice > /dev/null 2>&1", exitstat=exitstat, cmdstat=ios)
        if (exitstat /= 0 .or. ios /= 0) then
            print '(a)', "LibreOffice comparison skipped: no soffice"
            return
        end if
        call get_environment_variable("TMPDIR", tmp, n)
        if (n == 0) tmp = "/tmp"
        dir = trim(tmp) // "/fortsheet-test"
        call execute_command_line("rm -rf " // dir // " && mkdir -p " // dir)
        s = book_add_sheet(b, "Sheet1")
        fods = '<?xml version="1.0" encoding="UTF-8"?><office:document xmlns:office="urn:oasis:names:tc:' // &
            'opendocument:xmlns:office:1.0" xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" ' // &
            'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" xmlns:of="urn:oasis:names:tc:' // &
            'opendocument:xmlns:of:1.2" office:version="1.3" office:mimetype=' // &
            '"application/vnd.oasis.opendocument.spreadsheet"><office:body><office:spreadsheet>' // &
            '<table:table table:name="Sheet1">'
        do k = 1, max(size(DATA), size(EXCEL))
            fods = fods // '<table:table-row>'
            if (k <= size(DATA)) then
                call book_set(b, s, k, 1, trim(DATA(k)))
                fods = fods // '<table:table-cell office:value-type="float" office:value="' // trim(DATA(k)) // '"/>'
            else
                fods = fods // '<table:table-cell/>'
            end if
            if (k <= size(EXCEL)) then
                call book_set(b, s, k, 2, "=" // trim(EXCEL(k)))
                fods = fods // '<table:table-cell table:formula="of:=' // xml(trim(OPEN(k))) // '"/>'
            end if
            fods = fods // '</table:table-row>'
        end do
        fods = fods // '</table:table></office:spreadsheet></office:body></office:document>'
        open (newunit=u, file=dir // "/t.fods", status="replace", access="stream", form="unformatted")
        write (u) fods
        close (u)
        call execute_command_line("cd " // dir // " && timeout 120 soffice --headless --convert-to csv t.fods > /dev/null 2>&1", &
            exitstat=exitstat)
        open (newunit=u, file=dir // "/t.csv", status="old", access="stream", form="unformatted", iostat=ios)
        if (ios /= 0 .or. exitstat /= 0) then
            print '(a)', "LibreOffice comparison skipped: soffice did not convert"
            return
        end if
        inquire (unit=u, size=n)
        allocate (character(len=n) :: csv)
        read (u) csv
        close (u)
        l = book_add_sheet(lo, "LibreOffice")
        call csv_read(csv, lo%sheets(l))
        do k = 1, size(EXCEL)
            mine = num_at(b, s, k, 2)
            theirs = num_at(lo, l, k, 2)
            call check(kind_at(lo, l, k, 2) == V_NUMBER .and. &
                abs(mine - theirs) <= 1.0d-6 * max(1.0d0, abs(theirs)), &
                "as LibreOffice: " // trim(EXCEL(k)) // " = " // to_text(sheet_value(b%sheets(s), k, 2)) // &
                ", LibreOffice " // to_text(sheet_value(lo%sheets(l), k, 2)))
        end do
    end subroutine check_libreoffice

    double precision function num_at(b, s, r, c)
        type(book_t), intent(in) :: b
        integer, intent(in) :: s, r, c
        type(value_t) :: v
        v = sheet_value(b%sheets(s), r, c)
        num_at = v%num
    end function num_at

    integer function kind_at(b, s, r, c)
        type(book_t), intent(in) :: b
        integer, intent(in) :: s, r, c
        type(value_t) :: v
        v = sheet_value(b%sheets(s), r, c)
        kind_at = v%kind
    end function kind_at

    function xml(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            select case (s(k:k))
            case ('"'); t = t // "&quot;"
            case ("<"); t = t // "&lt;"
            case (">"); t = t // "&gt;"
            case ("&"); t = t // "&amp;"
            case default; t = t // s(k:k)
            end select
        end do
    end function xml
end program test_fortsheet
