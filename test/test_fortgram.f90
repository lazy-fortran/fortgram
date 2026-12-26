!> The operations on a small language, whose results can be read off the rules.
program test_fortgram
    use fortgram, only: grammar, new_grammar, edition, dialect, check, changes, used, without_missing, &
        operator(+), operator(-), operator(.only.)
    implicit none
    character(len=1), parameter :: NL = new_line('a')
    type(grammar) :: all, g
    logical :: is_passed = .true.

    all = new_grammar('program')
    call all%add('program = [ statement ] ... END', since=1990)
    call all%add('statement = loop-stmt', since=1990)
    call all%add('statement = print-stmt', since=1990)
    call all%add('statement = pause-stmt', since=1990, until=1990)
    call all%add('loop-stmt = DO [ loop-control ]', since=1990)
    call all%add('loop-control = variable-name = expr , expr [ , expr ]', since=1990)
    call all%add('loop-control = CONCURRENT ( index-list ) [ locality ] ...', since=2008)
    call all%add('locality = LOCAL ( variable-name-list )', since=2018)
    call all%add('index = index-name = expr : expr', since=2008)
    call all%add('print-stmt = PRINT scalar-expr-list', since=1990)
    call all%add('pause-stmt = PAUSE', since=1990, until=1990)
    call all%add('expr = name [ + name ] ...', since=1990)
    call all%add('name = letter [ letter ] ...', since=1990)

    call expect('all rules', check(all, 'letter'), '')
    call expect('a rule that is given', check(all), 'missing: letter'//NL)
    call expect('an edition that needs a later rule', check(edition(all, 2008), 'letter'), 'missing: locality'//NL)

    call expect('changes', changes(edition(all, 1990), edition(all, 1995)), &
        '- statement = pause-stmt'//NL//'- pause-stmt = PAUSE'//NL)

    ! an optional part goes alone, also with its repetition
    g = edition(all, 2018)
    call expect('without an optional part', changes(g, g - 'locality'), &
        '- loop-control = CONCURRENT ( index-list ) [ locality ] ...'//NL// &
        '- locality = LOCAL ( variable-name-list )'//NL// &
        '+ loop-control = CONCURRENT ( index-list )'//NL)
    ! a way that needs the rule goes as a whole, also if it needs the rule for a list
    ! with it goes `locality`, which nothing else needs
    call expect('without a needed part', changes(g, g - 'index'), &
        '- loop-control = CONCURRENT ( index-list ) [ locality ] ...'//NL// &
        '- locality = LOCAL ( variable-name-list )'//NL// &
        '- index = index-name = expr : expr'//NL)
    ! rules that lose all their ways take the ways with them that need them
    call expect('without the rule of all others', changes(g, g - 'expr index'), &
        '- statement = print-stmt'//NL// &
        '- loop-stmt = DO [ loop-control ]'//NL//'- loop-control = variable-name = expr , expr [ , expr ]'//NL// &
        '- loop-control = CONCURRENT ( index-list ) [ locality ] ...'//NL// &
        '- locality = LOCAL ( variable-name-list )'//NL// &
        '- index = index-name = expr : expr'//NL//'- print-stmt = PRINT scalar-expr-list'//NL// &
        '- expr = name [ + name ] ...'//NL//'- name = letter [ letter ] ...'//NL//'+ loop-stmt = DO'//NL)

    ! a word is the same as the rules that contain it
    call expect('without a word', changes(g, g - 'LOCAL'), changes(g, g - 'locality'))
    call expect('without the word of a rule with several ways', changes(g, g - 'CONCURRENT'), changes(g, g - 'index'))
    call expect('without a sign', changes(g, g - '='), changes(g, g - 'loop-control'))

    call expect('without a way', changes(g, g - ['statement = print-stmt']), &
        '- statement = print-stmt'//NL//'- print-stmt = PRINT scalar-expr-list'//NL)
    call expect('without the only way', changes(g, g - ['locality = LOCAL ( variable-name-list )']), &
        changes(g, g - 'locality'))

    call expect('only', changes(g, g .only. ['loop-control = variable-name = expr , expr']), &
        '- loop-control = variable-name = expr , expr [ , expr ]'//NL// &
        '- loop-control = CONCURRENT ( index-list ) [ locality ] ...'//NL// &
        '- locality = LOCAL ( variable-name-list )'//NL//'- index = index-name = expr : expr'//NL// &
        '+ loop-control = variable-name = expr , expr'//NL)
    call expect('a rule that nothing needs', check(g + [character(len=20) :: 'index = name', 'other = name'], 'letter'), &
        'not needed: other'//NL)

    call expect('used rules only', changes(g, used(g + ['other = name'])), '')
    call expect('changes for an edition', changes(g, g + without_missing([character(len=12) :: 'expr = LARGE', 'other = SMALL'], g)), &
        '+ expr = LARGE'//NL)

    call expect('a way that exists', check(g + ['expr = name [ + name ] ...'], 'letter'), &
        'twice: expr = name [ + name ] ...'//NL)
    call expect('a bracket too much', check(g + ['expr = name ] [ + name ]'], 'letter'), 'brackets: expr = name ] [ + name ]'//NL)
    call expect('a dialect', changes(g, g + dialect('small', [character(len=20) :: 'expr = number', 'number = DIGIT'])), &
        '+ expr = number'//NL//'+ number = DIGIT'//NL)
    g = g + dialect('small', ['expr = number'])
    call expect('the origin of a way', g%ways(g%count)%dialect, 'small')

    if (.not. is_passed) error stop 1
    print '(a)', 'fortgram: all operations as expected'

contains

    subroutine expect(what, is, should_be)
        character(len=*), intent(in) :: what, is, should_be
        if (is == should_be .and. len(is) == len(should_be)) return
        is_passed = .false.
        print '(a)', 'FAILED: '//what//NL//'is:'//NL//is//'should be:'//NL//should_be
    end subroutine expect

end program test_fortgram
