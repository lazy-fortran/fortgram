!> Finds the syntax rules in the text of a language standard that writes them as Fortran's
!> does, and prints each way to read a rule on a line of its own:
!>
!>     R821 loop-control is [ , ] do-variable = scalar-int-expr, scalar-int-expr
!>                       or [ , ] WHILE ( scalar-logical-expr )
!>
!> becomes `821 loop-control = [ , ] do-variable = ...` and `821 loop-control = [ , ] WHILE ...`.
!> Input is text in UTF-8 that keeps the columns of the page. A rule that occurs again, as in an
!> annex with all rules, is read once.
program rules_from_text
    use, intrinsic :: iso_fortran_env, only: iostat_end
    implicit none
    !> Definitions stand further to the right than running text, also on the next page.
    integer, parameter :: DEFINITION_COLUMN = 20
    character(len=1), parameter :: THREE_BYTES = char(226)
    character(len=2000) :: line, definition
    character(len=80) :: name
    character(len=8) :: number
    integer :: status, first
    logical :: in_rule, is_new_page, has_gap
    logical :: is_known(9999) = .false.

    in_rule = .false.
    is_new_page = .false.
    has_gap = .false.
    definition = ''
    do
        read (*, '(a)', iostat=status) line
        if (status == iostat_end) exit
        call replace_signs(line)
        call remove_line_number(line)
        first = verify(line, ' '//achar(9)//achar(12))
        if (first == 0) then
            has_gap = .true.
        else if (is_page_edge(line)) then
            is_new_page = .true.
        else
            call read_line(line(first:), first)
            is_new_page = .false.
            has_gap = .false.
        end if
    end do
    call end_way()

contains

    !> Typographic minus signs and apostrophes, which have three bytes, become those of the language.
    subroutine replace_signs(line)
        character(len=*), intent(inout) :: line
        integer :: i
        i = index(line, THREE_BYTES)
        do while (i > 0 .and. i < len(line) - 2)
            select case (iachar(line(i + 1:i + 1))*256 + iachar(line(i + 2:i + 2)))
            case (136*256 + 146, 128*256 + 147)
                line(i:i + 2) = '-'
            case (128*256 + 152, 128*256 + 153)
                line(i:i + 2) = ''''
            case default
                line(i:i + 2) = ' '
            end select
            i = index(line, THREE_BYTES)
        end do
    end subroutine replace_signs

    !> Editors' drafts number the lines of a page: at most three digits, then the text.
    subroutine remove_line_number(line)
        character(len=*), intent(inout) :: line
        integer :: first, last
        first = verify(line, ' ')
        if (first == 0) return
        last = first + verify(line(first:), '0123456789') - 2
        if (last < first .or. last > first + 2) return
        if (line(last + 1:last + 1) == ' ') line(first:last) = ' '
    end subroutine remove_line_number

    logical function is_page_edge(line)
        character(len=*), intent(in) :: line
        is_page_edge = index(line, '== page') > 0 .or. index(line, 'J3/') > 0 .or. index(line, 'WD 1539') > 0 .or. &
            index(line, 'ISO/IEC') > 0 .or. verify(line, ' 0123456789') == 0
    end function is_page_edge

    subroutine read_line(text, at)
        character(len=*), intent(in) :: text
        integer, intent(in) :: at
        integer :: a, b, c, d, i
        call split_rule(text, a, b, c, d)
        if (d > 0) then
            call end_way()
            read (text(2:a), *) i
            in_rule = .not. is_known(i)
            is_known(i) = .true.
            number = text(2:a)
            name = text(b:c)
            definition = text(d + 2:)
        else if (in_rule .and. text(1:3) == 'or ' .and. at >= DEFINITION_COLUMN) then
            call end_way()
            in_rule = .true.
            definition = text(3:)
        else if (in_rule .and. at >= DEFINITION_COLUMN .and. (.not. has_gap .or. is_new_page)) then
            definition = trim(definition)//' '//text
        else
            call end_way()
        end if
    end subroutine read_line

    !> 'R821 loop-control is ...': the number ends at a, the name is b to c, `is` begins at d. d = 0 if it is something else.
    subroutine split_rule(text, a, b, c, d)
        character(len=*), intent(in) :: text
        integer, intent(out) :: a, b, c, d
        character(len=*), parameter :: NAME_LETTERS = 'abcdefghijklmnopqrstuvwxyz0123456789-'
        integer :: rest
        b = 0
        c = 0
        d = 0
        a = 0
        if (text(1:1) /= 'R') return
        a = verify(text(2:), '0123456789')
        if (a < 3) return
        rest = verify(text(a + 1:), ' ')
        if (rest < 2) return
        b = a + rest
        c = b + verify(text(b:), NAME_LETTERS) - 2
        if (c < b) return
        ! a long name can touch the word behind it
        if (c - b > 6 .and. text(max(c - 5, 1):c) == 'stmtis') c = c - 2
        rest = verify(text(c + 1:), ' ')
        if (rest == 1 .and. text(c + 1:c + 3) == 'is ') d = c + 1
        if (rest < 2) return
        if (text(c + rest:c + rest + 2) == 'is ') d = c + rest
    end subroutine split_rule

    subroutine end_way()
        if (in_rule) print '(4a)', trim(number), ' ', trim(name), ' = '//trim(with_single_blanks(definition))
        in_rule = .false.
        definition = ''
    end subroutine end_way

    !> One blank between two parts, and none inside of a part.
    function with_single_blanks(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: out
        character(len=*), parameter :: TWO(9) = ['(/', '/)', '=>', '::', '**', '//', '==', '/=', '<=']
        integer :: at, last, n, i
        character(len=1) :: c
        out = ''
        n = 0
        at = 1
        do while (at <= len_trim(text))
            c = text(at:at)
            if (c == ' ' .or. iachar(c) > 126 .or. iachar(c) < 32) then
                at = at + 1
                cycle
            end if
            last = at
            if (scan(c, 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789') > 0) then
                last = at + verify(text(at:)//' ', &
                    'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-') - 2
            else if (c == '.') then
                last = end_of_dots(text, at)
            else
                do i = 1, size(TWO)
                    if (text(at:min(at + 1, len(text))) == TWO(i)) last = at + 1
                end do
                if (text(at:min(at + 1, len(text))) == '>=') last = at + 1
            end if
            if (n > 0) n = n + 1
            if (c == '.' .and. last > at + 1 .and. scan(text(at:last), 'ABCDEFGHIJKLMNOPQRSTUVWXYZ') == 0) then
                out(n + 1:n + 3) = '...'
                n = n + 3
            else
                out(n + 1:n + last - at + 1) = text(at:last)
                n = n + last - at + 1
            end if
            at = last + 1
        end do
    end function with_single_blanks

    !> '...', '. . .' and '.NOT.' are one part each.
    integer function end_of_dots(text, at) result(last)
        character(len=*), intent(in) :: text
        integer, intent(in) :: at
        integer :: length
        last = at
        length = verify(text(at + 1:)//' ', 'ABCDEFGHIJKLMNOPQRSTUVWXYZ')
        if (length > 1) then
            if (text(at + length:at + length) == '.') last = at + length
            return
        end if
        if (text(at:min(at + 4, len(text))) == '. . .') last = at + 4
        if (text(at:min(at + 1, len(text))) == '..') last = at + 1
        if (text(at:min(at + 2, len(text))) == '...') last = at + 2
    end function end_of_dots

end program rules_from_text
