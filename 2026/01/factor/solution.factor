USING:
    assocs
    io.files io.encodings.utf8
    kernel
    math.parser math.statistics
    sequences
    sorting
    ;

IN: scratchpad

: file-numbers ( path -- numbers )
    utf8 file-lines [ string>number ] map ;

: most-common ( numbers n -- ns )
    [ histogram inv-sort-values ] dip head keys ;

: least-common ( numbers n -- ns )
    [ sorted-histogram ] dip head keys ;

: part-one ( path -- n )
    file-numbers 3 most-common product ;

: part-two ( path -- n )
    file-numbers 3 least-common product ;

: solutions ( path -- part-1 part-2 )
    [ part-one ] [ part-two ] bi ;
