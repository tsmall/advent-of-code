USING: combinators hash-sets io.files io.encodings.utf8 kernel math math.combinatorics math.parser sequences sequences.extras sets shuffle splitting ;

IN: scratchpad


! Number Replacement -----------------------------------------------------------

: replace-number ( n to from -- n' )
    rot [ = ] keep swapd ? ;

: replace-all-numbers ( n to from -- n' )
    rot dup 10 >=
    [
        10 /mod
        2swap [ replace-number ] 2keep
        [ swap ] 2dip replace-all-numbers
        10 * +
    ]
    [ -rot replace-number ] if ;

! Parsing ----------------------------------------------------------------------

: parse-replacement ( str -- quot )
    "->" split1
    [ string>number ] bi@
    swap '[ _ _ replace-all-numbers ] ;

: parse-button ( str -- quot )
    {
        { [ dup "oct" = ]
          [ drop [ >oct string>number ] ] }

        { [ dup "bksp" = ]
          [ drop [ 10 /i ] ] }

        { [ dup first CHAR: * = ]
          [ 1 tail string>number '[ _ * ] ] }

        { [ dup first CHAR: / = ]
          [ 1 tail string>number '[ _ /i ] ] }

        { [ dup "->" swap subseq? ]
          [ parse-replacement ] }

        [ string>number '[ 10 * _ + ] ]
    } cond ;

: parse-buttons ( str -- quots )
    "[] \t\r\n" split
    [ empty? not ] filter
    [ parse-button ] map ;

! Breadth-First Search ---------------------------------------------------------

: reachable-numbers ( n buttons -- numbers )
    swap '[ _ swap call( n -- n' ) ] map ;

: expand-frontier ( frontier buttons -- candidates )
    '[ _ reachable-numbers ] map-concat ;

: search-step ( visited frontier buttons -- visited' frontier' )
    [ members ] dip expand-frontier
    [ 10000 < ] filter
    over diff
    [ union ] keep ;

: find-possible-numbers ( buttons -- numbers )
    HS{ 0 } { 0 } rot
    [ over null? not ]
    [ [ search-step ] keep ] while
    2drop ;

! Main Logic -------------------------------------------------------------------

: possible-button-sequences ( buttons -- buttons' )
    [ swap all-selections ] curry
    { 1 2 3 } swap map concat ;

: run-buttons ( buttons -- n )
    0 [ call( n -- n' ) ] reduce ;

: read-buttons ( path -- buttons )
    utf8 file-contents parse-buttons ;

: part-one ( path -- n )
    read-buttons
    possible-button-sequences
    [ run-buttons ] map
    >hash-set members sum ;

: part-two ( path -- n )
    read-buttons
    find-possible-numbers
    members sum ;
