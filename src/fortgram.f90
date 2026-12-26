!> A grammar as a list of ways to read each rule, in the notation of the Fortran standard:
!>
!>     loop-control = [ , ] WHILE ( scalar-logical-expr )
!>
!> Words are capitals, other names are rules, `[ ]` can be missing, `...` repeats what stands in
!> front of it. A rule with several ways has several lines. `xyz-list`, `scalar-xyz` and
!> `xyz-name` need no rule of their own.
module fortgram
    implicit none
    private
    public :: grammar, way, new_grammar, edition, dialect, check, changes, used, without_missing, base_rule, next_part
    public :: operator(+), operator(-), operator(.only.)

    !> One way to read a rule.
    type :: way
        character(len=:), allocatable :: rule, text   ! loop-control, [ , ] WHILE ( scalar-logical-expr )
        integer :: number = 0                       ! of the rule in the newest standard that has it
        integer :: since = 0, until = 0             ! first and last edition that has it, 0: open
        character(len=:), allocatable :: dialect    ! empty for the standard
    end type way

    type :: grammar
        character(len=:), allocatable :: start      ! the rule for a whole program
        type(way), allocatable :: ways(:)
        integer :: count = 0
    contains
        procedure :: add
        procedure :: has_rule
    end type grammar

    interface operator(+)
        module procedure with_ways, with_grammar
    end interface operator(+)

    interface operator(-)
        module procedure without_rules, without_ways
    end interface operator(-)

    interface operator(.only.)
        module procedure with_these_ways_only
    end interface operator(.only.)

contains

    function new_grammar(start) result(g)
        character(len=*), intent(in) :: start
        type(grammar) :: g
        g%start = start
        allocate (g%ways(64))
    end function new_grammar

    !> 'rule = text'
    subroutine add(self, line, number, since, until, dialect)
        class(grammar), intent(inout) :: self
        character(len=*), intent(in) :: line
        integer, intent(in), optional :: number, since, until
        character(len=*), intent(in), optional :: dialect
        type(way), allocatable :: more(:)
        integer :: at
        at = index(line, ' = ')
        if (at == 0) error stop 'fortgram: a rule needs the form "name = text"'
        if (self%count == size(self%ways)) then
            allocate (more(2*self%count))
            more(1:self%count) = self%ways
            call move_alloc(more, self%ways)
        end if
        self%count = self%count + 1
        associate (w => self%ways(self%count))
            w%rule = line(1:at - 1)
            w%text = trim(line(at + 3:))
            w%dialect = ''
            if (present(number)) w%number = number
            if (present(since)) w%since = since
            if (present(until)) w%until = until
            if (present(dialect)) w%dialect = dialect
        end associate
    end subroutine add

    subroutine keep(g, kept)
        type(grammar), intent(inout) :: g
        logical, intent(in) :: kept(:)
        type(way), allocatable :: rest(:)
        integer :: i, n
        n = count(kept)
        allocate (rest(max(n, 1)))
        n = 0
        do i = 1, g%count
            if (.not. kept(i)) cycle
            n = n + 1
            rest(n) = g%ways(i)
        end do
        call move_alloc(rest, g%ways)
        g%count = n
    end subroutine keep

    pure logical function has_rule(self, name)
        class(grammar), intent(in) :: self
        character(len=*), intent(in) :: name
        integer :: i
        has_rule = .true.
        do i = 1, self%count
            if (len(self%ways(i)%rule) == len(name)) then
                if (self%ways(i)%rule == name) return
            end if
        end do
        has_rule = .false.
    end function has_rule

    pure logical function is_word(part)
        character(len=*), intent(in) :: part
        is_word = part(1:1) >= 'A' .and. part(1:1) <= 'Z'
    end function is_word

    pure logical function has_word(g, name)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: name
        integer :: i
        has_word = .false.
        if (.not. is_word(name)) return
        do i = 1, g%count
            has_word = has_word .or. index(' '//g%ways(i)%text//' ', ' '//name//' ') > 0
        end do
    end function has_word

    ! ------ Languages as expressions

    !> What an edition of the standard contains.
    function edition(all, year) result(g)
        type(grammar), intent(in) :: all
        integer, intent(in) :: year
        type(grammar) :: g
        integer :: i
        g = all
        call keep(g, [(all%ways(i)%since <= year .and. &
            (all%ways(i)%until == 0 .or. all%ways(i)%until >= year) .and. all%ways(i)%dialect == '', i=1, all%count)])
    end function edition

    !> A grammar with rules of a dialect only, to be added to another one.
    function dialect(name, lines) result(g)
        character(len=*), intent(in) :: name, lines(:)
        type(grammar) :: g
        integer :: i
        g = new_grammar('')
        do i = 1, size(lines)
            call g%add(trim(lines(i)), dialect=name)
        end do
    end function dialect

    function with_ways(g, lines) result(r)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: lines(:)
        type(grammar) :: r
        r = g + dialect('', lines)
    end function with_ways

    function with_grammar(g, more) result(r)
        type(grammar), intent(in) :: g, more
        type(grammar) :: r
        integer :: i
        r = g
        do i = 1, more%count
            call add_way(r, more%ways(i))
        end do
    end function with_grammar

    subroutine add_way(g, w)
        type(grammar), intent(inout) :: g
        type(way), intent(in) :: w
        call g%add(w%rule//' = '//w%text, w%number, w%since, w%until, w%dialect)
    end subroutine add_way

    !> Without the rules and words named here, separated by blanks, without all that needs them, and
    !> without the rules that nothing needs any more. `- 'POINTER'` takes all that has this word.
    function without_rules(g, names) result(r)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: names
        type(grammar) :: r
        r = without_users(g, names)
        call remove_unused(r, before=g)
    end function without_rules

    !> An optional part that contains one of the rules goes, otherwise the whole way, and a rule without ways too.
    function without_users(g, names) result(r)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: names
        type(grammar) :: r
        character(len=:), allocatable :: gone, name, text
        logical, allocatable :: kept(:)
        integer :: at, i, j
        r = g
        gone = ' '
        at = 1
        do while (next_part(names, at, name))
            if (.not. (g%has_rule(name) .or. has_word(g, name))) &
                error stop 'fortgram: "-" with a rule or word that does not exist: '//name
            gone = gone//name//' '
        end do
        do
            allocate (kept(r%count), source=.true.)
            do i = 1, r%count
                kept(i) = .not. contains_rule(gone, r%ways(i)%rule)
                if (.not. kept(i)) cycle
                text = without(r%ways(i)%text, gone, kept(i))
                r%ways(i)%text = text
            end do
            if (all(kept)) return
            do i = 1, r%count
                if (kept(i) .or. contains_rule(gone, r%ways(i)%rule)) cycle
                do j = 1, r%count
                    if (kept(j) .and. r%ways(j)%rule == r%ways(i)%rule) exit
                end do
                if (j > r%count) gone = gone//r%ways(i)%rule//' '
            end do
            call keep(r, kept)
            deallocate (kept)
        end do
    end function without_users

    !> Without all rules that nothing needs.
    function used(g) result(r)
        type(grammar), intent(in) :: g
        type(grammar) :: r
        character(len=:), allocatable :: needed
        integer :: i
        r = g
        needed = needed_rules(g)
        call keep(r, [(contains_rule(needed, r%ways(i)%rule), i=1, r%count)])
    end function used

    !> The lines whose rules exist in `g`: changes that are written once for several editions.
    function without_missing(lines, g) result(there)
        character(len=*), intent(in) :: lines(:)
        type(grammar), intent(in) :: g
        character(len=len(lines)), allocatable :: there(:)
        integer :: i
        there = pack(lines, [(g%has_rule(lines(i)(:index(lines(i), ' = ') - 1)), i=1, size(lines))])
    end function without_missing

    !> Rules that something in `before` needs and nothing in `g`.
    subroutine remove_unused(g, before)
        type(grammar), intent(inout) :: g
        type(grammar), intent(in) :: before
        character(len=:), allocatable :: now, then
        integer :: i
        now = needed_rules(g)
        then = needed_rules(before)
        call keep(g, [(contains_rule(now, g%ways(i)%rule) .or. .not. contains_rule(then, g%ways(i)%rule), i=1, g%count)])
    end subroutine remove_unused

    pure logical function contains_rule(names, rule)
        character(len=*), intent(in) :: names, rule
        contains_rule = index(names, ' '//rule//' ') > 0
    end function contains_rule

    !> Without these ways to read their rules, which have to exist, and without the rules that this leaves without a way.
    function without_ways(g, lines) result(r)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: lines(:)
        type(grammar) :: r, gone
        character(len=:), allocatable :: names
        integer :: i
        gone = dialect('', lines)
        do i = 1, gone%count
            if (.not. has_way(g, gone%ways(i))) error stop 'fortgram: "-" with a way that does not exist: '//trim(lines(i))
        end do
        r = g
        call keep(r, [(.not. has_way(gone, r%ways(i)), i=1, r%count)])
        names = ''
        do i = 1, gone%count
            if (r%has_rule(gone%ways(i)%rule)) cycle
            names = names//gone%ways(i)%rule//' '
            r = r + [gone%ways(i)%rule//' = '//gone%ways(i)%text]
        end do
        r = without_users(r, names)
        call remove_unused(r, before=g)
    end function without_ways

    !> `text` without its optional parts that need a rule in `gone`. `is_left` is false if another part needs one.
    recursive function without(text, gone, is_left) result(r)
        character(len=*), intent(in) :: text, gone
        logical, intent(out) :: is_left
        character(len=:), allocatable :: r, part, inner
        integer :: at, first
        logical :: is_inner_left
        r = text
        is_left = .true.
        ! the rules lbracket and rbracket
        if (text == '[' .or. text == ']') return
        r = ''
        is_inner_left = .true.
        at = 1
        do while (next_part(text, at, part))
            if (part == '[') then
                first = at
                call skip_brackets(text, at)
                inner = without(text(first:at - 3), gone, is_inner_left)
                if (is_inner_left .and. inner /= '') r = r//' [ '//inner//' ]'
                if (inner == '') is_inner_left = .false.
            else if (part == '...') then
                if (is_inner_left) r = r//' ...'
                is_inner_left = .true.
            else
                if (contains_rule(gone, base_rule(part)) .or. is_word(part) .and. contains_rule(gone, part)) is_left = .false.
                r = r//' '//part
                is_inner_left = .true.
            end if
        end do
        if (len(r) > 0) r = r(2:)
    end function without

    !> From behind a `[` to behind the `]` that belongs to it.
    subroutine skip_brackets(text, at)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: at
        character(len=:), allocatable :: part
        integer :: depth
        depth = 1
        do while (depth > 0)
            if (.not. next_part(text, at, part)) error stop 'fortgram: "]" is missing in: '//text
            if (part == '[') depth = depth + 1
            if (part == ']') depth = depth - 1
        end do
    end subroutine skip_brackets

    !> The rules named in `lines` are read in these ways only, without the rules that nothing needs any more.
    function with_these_ways_only(g, lines) result(r)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: lines(:)
        type(grammar) :: r, new
        character(len=:), allocatable :: finished
        integer :: i, j
        new = dialect('', lines)
        do i = 1, new%count
            if (.not. g%has_rule(new%ways(i)%rule)) &
                error stop 'fortgram: ".only." with a rule that does not exist: '//new%ways(i)%rule
        end do
        r = new_grammar(g%start)
        finished = ' '
        do i = 1, g%count
            associate (w => g%ways(i))
                if (.not. new%has_rule(w%rule)) then
                    call add_way(r, w)
                else if (.not. contains_rule(finished, w%rule)) then
                    do j = 1, new%count
                        if (new%ways(j)%rule == w%rule) call r%add(w%rule//' = '//new%ways(j)%text, w%number)
                    end do
                    finished = finished//w%rule//' '
                end if
            end associate
        end do
        call remove_unused(r, before=g)
    end function with_these_ways_only

    ! ------ Parts of a rule

    !> The part of `text` that begins at or behind `at`. False at the end.
    logical function next_part(text, at, part) result(found)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: at
        character(len=:), allocatable, intent(out) :: part
        integer :: first, length
        !$fo require(at >= 1)
        !$fo ensure(at >= 1)
        part = ''
        found = .false.
        if (at > len(text)) return
        first = verify(text(at:), ' ')
        if (first == 0) then
            at = len(text) + 1
            return
        end if
        first = at + first - 1
        length = index(text(first:)//' ', ' ') - 1
        part = text(first:first + length - 1)
        at = first + length + 1
        found = .true.
    end function next_part

    !> The rule that a part refers to: empty for words, signs and names.
    pure function base_rule(part) result(rule)
        character(len=*), intent(in) :: part
        character(len=:), allocatable :: rule
        rule = stem(part)
        if (is_name(rule)) rule = ''
    end function base_rule

    !> `xyz` for scalar-xyz-list, empty for words and signs.
    pure function stem(part) result(rule)
        character(len=*), intent(in) :: part
        character(len=:), allocatable :: rule
        rule = ''
        if (part(1:1) < 'a' .or. part(1:1) > 'z') return
        rule = part
        if (index(rule, 'scalar-') == 1) rule = rule(8:)
        if (index(rule, '-list', back=.true.) == max(len(rule) - 4, 1)) rule = rule(:len(rule) - 5)
    end function stem

    pure logical function is_name(rule)
        character(len=*), intent(in) :: rule
        is_name = rule == 'name' .or. index(rule, '-name', back=.true.) == max(len(rule) - 4, 1)
    end function is_name

    ! ------ Checks

    !> Mistakes, one line each: a rule that is needed and missing, one that nothing needs, a way that
    !> occurs twice or lacks a bracket. `given` are the rules that the text around the grammar defines, such as `letter`.
    function check(g, given) result(report)
        type(grammar), intent(in) :: g
        character(len=*), intent(in), optional :: given
        character(len=:), allocatable :: report, needed, known, rule
        integer :: at, i, j
        report = ''
        known = ' '
        if (present(given)) known = ' '//given//' '
        needed = needed_rules(g)
        at = 1
        do while (next_part(needed, at, rule))
            if (.not. (g%has_rule(rule) .or. contains_rule(known, rule))) report = report//'missing: '//rule//new_line('a')
        end do
        do i = 1, g%count
            associate (w => g%ways(i))
                if (.not. contains_rule(needed, w%rule)) then
                    report = report//'not needed: '//w%rule//new_line('a')
                    needed = needed//w%rule//' '
                end if
                if (.not. has_pairs(w%text)) report = report//'brackets: '//w%rule//' = '//w%text//new_line('a')
                do j = 1, i - 1
                    if (same_way(g%ways(j), w)) report = report//'twice: '//w%rule//' = '//w%text//new_line('a')
                end do
            end associate
        end do
    end function check

    !> Every `[` has its `]`.
    logical function has_pairs(text)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: part
        integer :: at, depth
        has_pairs = text == '[' .or. text == ']'
        if (has_pairs) return
        at = 1
        depth = 0
        do while (next_part(text, at, part))
            if (part == '[') depth = depth + 1
            if (part == ']') depth = depth - 1
            if (depth < 0) return
        end do
        has_pairs = depth == 0
    end function has_pairs

    !> The rules that can occur in a program, with blanks around each.
    function needed_rules(g) result(needed)
        type(grammar), intent(in) :: g
        character(len=:), allocatable :: needed, rule
        integer :: at
        needed = ' '//g%start//' '
        at = 1
        do while (next_part(needed, at, rule))
            call add_needed(g, rule, needed)
        end do
    end function needed_rules

    subroutine add_needed(g, rule, needed)
        type(grammar), intent(in) :: g
        character(len=*), intent(in) :: rule
        character(len=:), allocatable, intent(inout) :: needed
        character(len=:), allocatable :: part
        integer :: i, at
        do i = 1, g%count
            if (g%ways(i)%rule /= rule) cycle
            at = 1
            do while (next_part(g%ways(i)%text, at, part))
                part = stem(part)
                if (part == '') cycle
                if (is_name(part) .and. .not. g%has_rule(part)) part = 'name'
                if (.not. contains_rule(needed, part)) needed = needed//part//' '
            end do
        end do
    end subroutine add_needed

    !> What `b` has and `a` has not, with `+`, and the other way round with `-`.
    function changes(a, b) result(report)
        type(grammar), intent(in) :: a, b
        character(len=:), allocatable :: report
        integer :: i
        report = ''
        do i = 1, a%count
            if (.not. has_way(b, a%ways(i))) report = report//'- '//a%ways(i)%rule//' = '//a%ways(i)%text//new_line('a')
        end do
        do i = 1, b%count
            if (.not. has_way(a, b%ways(i))) report = report//'+ '//b%ways(i)%rule//' = '//b%ways(i)%text//new_line('a')
        end do
    end function changes

    pure logical function has_way(g, w)
        type(grammar), intent(in) :: g
        type(way), intent(in) :: w
        integer :: i
        has_way = .true.
        do i = 1, g%count
            if (same_way(g%ways(i), w)) return
        end do
        has_way = .false.
    end function has_way

    pure logical function same_way(a, b)
        type(way), intent(in) :: a, b
        same_way = a%rule == b%rule .and. a%text == b%text
    end function same_way

end module fortgram
