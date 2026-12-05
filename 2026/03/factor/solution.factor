USING:
    arrays
    fry
    hash-sets
    io.files io.encodings.utf8
    kernel
    math math.combinatorics math.vectors
    namespaces
    sequences sequences.extras
    sets
    splitting
    ;

IN: scratchpad


! Input Parsing

: tree-xs ( row -- xs )
    CHAR: # indices* ;

: parse-map ( str -- rows )
    split-lines [ tree-xs ] map ;

: parse-map-points ( str -- points )
    parse-map
    [ '[ _ 2array ] map ] map-index concat ;


! Logic

SYMBOL: vector-predicate

: grid-aligned? ( vec -- ? )
    first2 [ 0 > ] [ zero? ] bi* and ;

: any-rotation? ( vec -- ? )
    first2 [ 0 > ] [ 0 >= ] bi* and ;

: valid-pair-vector? ( vec -- ? )
    vector-predicate get call( vec -- ? ) ;

: pairs ( points -- point-pairs )
    2 all-combinations ;

: pair-vector ( point-pair -- vec )
    first2 swap v- ;

: rotate-vector ( vec -- vec-90 )
    first2 neg swap 2array ;

: complete-square ( point-pair vec -- point-pair' )
    rotate-vector [ v+ ] curry map ;

: points-exist? ( all-points search-points -- ? )
    swap subset? ;

: is-square? ( points point-pair -- ? )
    dup pair-vector
    dup valid-pair-vector?
        [ complete-square points-exist? ]
        [ 3drop f ]
    if ;

: count-all-squares ( points -- n )
    dup >hash-set '[ _ swap is-square? ]
    2 swap count-combinations ;


! Main

: run ( path pred -- n )
    [ utf8 file-contents ] dip
    vector-predicate
    [ parse-map-points count-all-squares ]
    with-variable ;

: part-one ( path -- n )
    [ grid-aligned? ] run ;

: part-two ( path -- n )
    [ any-rotation? ] run ;
