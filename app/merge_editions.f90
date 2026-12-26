!> Joins the rules of several editions of a standard to one Fortran module, in which each way to
!> read a rule has the first and the last edition that contains it:
!>
!>     merge_editions fortran 1990 rules90 1995 rules95 ... > fortran_rules.f90
!>
!> The files come from `rules_from_text`, the oldest edition first.
program merge_editions
    use, intrinsic :: iso_fortran_env, only: iostat_end
    implicit none
    integer, parameter :: PIECE = 70
    type :: way
        character(len=:), allocatable :: line       ! rule = text
        integer :: number
        logical, allocatable :: is_in(:)            ! for each edition
    end type way
    type(way), allocatable :: ways(:)
    character(len=:), allocatable :: language
    integer, allocatable :: year(:)
    integer :: count, editions, e

    language = argument(1)
    editions = (command_argument_count() - 1)/2
    if (editions < 1) error stop 'usage: merge_editions LANGUAGE YEAR FILE [YEAR FILE] ...'
    allocate (year(editions), ways(4000))
    count = 0
    ! the newest edition gives the order and the numbers
    do e = editions, 1, -1
        year(e) = number_of(argument(2*e))
        call read_edition(argument(2*e + 1), e)
    end do
    call write_module()

contains

    function argument(k) result(text)
        integer, intent(in) :: k
        character(len=:), allocatable :: text
        integer :: length
        call get_command_argument(k, length=length)
        allocate (character(len=length) :: text)
        call get_command_argument(k, text)
    end function argument

    integer function number_of(text)
        character(len=*), intent(in) :: text
        read (text, *) number_of
    end function number_of

    subroutine read_edition(file, e)
        character(len=*), intent(in) :: file
        integer, intent(in) :: e
        character(len=2000) :: line
        character(len=:), allocatable :: before
        integer :: unit, status, at, k
        open (newunit=unit, file=file, status='old', action='read')
        before = ''
        do
            read (unit, '(a)', iostat=status) line
            if (status == iostat_end) exit
            at = index(line, ' ')
            ! what lists and names are is part of the notation
            if (index(line(at:), 'xyz') > 0) cycle
            k = find(trim(line(at + 1:)))
            if (k == 0) call insert(trim(line(at + 1:)), number_of(line(:at)), before, k)
            ways(k)%is_in(e) = .true.
            before = trim(line(at + 1:))
        end do
        close (unit)
    end subroutine read_edition

    !> Underscores that a page draws as lines are missing in its text, and dots of another font can stand
    !> at another place. The newer edition, which is read first, has them right.
    pure integer function find(line) result(k)
        character(len=*), intent(in) :: line
        do k = 1, count
            if (ways(k)%line == line) return
        end do
        do k = 1, count
            if (without_dots(ways(k)%line) == without_dots(line) .and. dots(ways(k)%line) == dots(line)) return
        end do
        k = 0
    end function find

    pure function without_dots(line) result(text)
        character(len=*), intent(in) :: line
        character(len=len(line)) :: text
        integer :: i, n
        text = ''
        n = 0
        do i = 1, len(line)
            if (scan(line(i:i), ' ._') > 0) cycle
            n = n + 1
            text(n:n) = line(i:i)
        end do
    end function without_dots

    pure integer function dots(line)
        character(len=*), intent(in) :: line
        integer :: i
        dots = 0
        do i = 1, len(line)
            if (line(i:i) == '.') dots = dots + 1
        end do
    end function dots

    pure function rule_of(line) result(rule)
        character(len=*), intent(in) :: line
        character(len=index(line, ' = ')) :: rule
        rule = line
    end function rule_of

    !> Behind the other ways of the same rule, or behind the rule that precedes it in its edition.
    subroutine insert(line, number, before, k)
        character(len=*), intent(in) :: line, before
        integer, intent(in) :: number
        integer, intent(out) :: k
        integer :: i, same, neighbour
        same = 0
        neighbour = 0
        do i = 1, count
            if (rule_of(ways(i)%line) == rule_of(line)) same = i
            if (before /= '') then
                if (rule_of(ways(i)%line) == rule_of(before)) neighbour = i
            end if
        end do
        k = count + 1
        if (neighbour > 0) k = neighbour + 1
        if (same > 0) k = same + 1
        do i = count, k, -1
            call move_way(ways(i), ways(i + 1))
        end do
        count = count + 1
        ways(k)%line = line
        ways(k)%number = number
        if (same > 0) ways(k)%number = ways(same)%number
        allocate (ways(k)%is_in(editions), source=.false.)
    end subroutine insert

    subroutine move_way(from, to)
        type(way), intent(inout) :: from, to
        call move_alloc(from%line, to%line)
        call move_alloc(from%is_in, to%is_in)
        to%number = from%number
    end subroutine move_way

    subroutine write_module()
        integer :: k, first, last
        print '(a)', '!> The syntax rules of '//language//' with the editions that contain them. Made by merge_editions'
        print '(a)', '!> of fortgram from the texts of the standards. Do not change it.'
        print '(a)', 'module '//language//'_rules'
        print '(a)', '    use fortgram, only: grammar, new_grammar'
        print '(a)', '    implicit none'
        print '(a)', '    private'
        print '(a)', '    public :: all_rules'
        print '(a)', 'contains'
        print '(a)', ''
        print '(a)', '    function all_rules() result(g)'
        print '(a)', '        type(grammar) :: g'
        print '(a)', "        g = new_grammar('program')"
        do k = 1, count
            last = 0
            do
                first = last + 1
                do while (first <= editions)
                    if (ways(k)%is_in(first)) exit
                    first = first + 1
                end do
                if (first > editions) exit
                last = first
                do while (last < editions)
                    if (.not. ways(k)%is_in(last + 1)) exit
                    last = last + 1
                end do
                call write_way(ways(k), first, last)
            end do
        end do
        print '(a)', '    end function all_rules'
        print '(a)', ''
        print '(a)', 'end module '//language//'_rules'
    end subroutine write_module

    subroutine write_way(w, first, last)
        type(way), intent(in) :: w
        integer, intent(in) :: first, last
        character(len=60) :: rest
        character(len=:), allocatable :: text
        integer :: at, cut
        write (rest, '(2(a,i0))') "', ", w%number, ', since=', year(first)
        if (last < editions) write (rest(len_trim(rest) + 1:), '(a,i0)') ', until=', year(last)
        text = quoted(w%line)
        write (*, '(a)', advance='no') "        call g%add('"
        at = 1
        do while (len(text) - at > PIECE)
            cut = at + index(text(at:at + PIECE), ' ', back=.true.) - 1
            print '(a)', text(at:cut)//"'// &"
            write (*, '(a)', advance='no') "            '"
            at = cut + 1
        end do
        print '(a)', text(at:)//trim(rest)//')'
    end subroutine write_way

    pure function quoted(text) result(r)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: r
        integer :: i
        r = ''
        do i = 1, len(text)
            r = r//text(i:i)
            if (text(i:i) == "'") r = r//"'"
        end do
    end function quoted

end program merge_editions
