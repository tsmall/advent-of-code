USING:
    arrays
    fry
    io.files io.encodings.utf8
    kernel
    math math.combinatorics math.vectors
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


! Part 1 Iterative Implementation

: distance ( x-pair -- d )
    first2 - abs ;

: square-exists? ( rows row-num x-pair -- ? )
    dup distance swapd + rot ?nth subset? ;

: x-pairs ( xs -- pairs )
    members 2 all-combinations ;

: count-row-squares ( rows row-num -- n )
    [ swap nth x-pairs ] 2keep
    '[ _ _ rot square-exists? ] count ;

: count-squares ( rows -- n )
    [ length <iota> ] keep
    [ swap count-row-squares ] curry map-sum ;


! TODO: Part 1 Set Implementation


! Part 2 Implementation

: parse-map-points ( str -- points )
    parse-map
    [ '[ _ 2array ] map ] map-index concat ;

: pairs ( points -- point-pairs )
    2 all-combinations ;

: pair-vector ( point-pair -- vec )
    first2 [ swap - ] 2map ;

: valid-pair-vector? ( vec -- ? )
    first2 [ 0 > ] [ 0 >= ] bi* and ;

: rotate-vector ( vec -- vec-90 )
    first2 neg swap 2array ;

: complete-square ( point-pair vec -- point-pair' )
    rotate-vector [ v+ ] curry map ;

: points-exist? ( all-points search-points -- ? )
    swap [ in? ] curry [ and ] map-reduce ;

: is-square? ( points point-pair -- ? )
    dup pair-vector
    dup valid-pair-vector?
        [ complete-square points-exist? ]
        [ 3drop f ]
    if ;

: count-all-squares ( points -- n )
    [ pairs ] keep
    [ swap is-square? ] curry count ;


! Main

: part-one ( path -- n )
    utf8 file-contents parse-map count-squares ;

: part-two ( path -- n )
    utf8 file-contents parse-map-points count-all-squares ;
