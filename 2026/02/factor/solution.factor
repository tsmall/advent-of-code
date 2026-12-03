USING:
    grouping
    kernel
    math math.order
    sequences
    sorting
    strings
    ;

IN: scratchpad

: distance ( current target -- distance )
    swap - 1 - 6 rem 1 + ;

: distances ( nums -- distances )
    2 clump [ first2 distance ] map ;

: color>number ( char -- n )
    "roygbv" index ;

: colors>numbers ( chars -- ns )
    [ color>number ] { } map-as ;

: part-one ( program -- n )
    colors>numbers 0 prefix distances sum ;

: rearrange ( program -- program )
    [ "rvbgyo" index ] sort-by >string ;

: part-two ( program -- n )
    rearrange part-one ;


! Alternative, mathematical solution to Part Two.

: lost-steps ( program -- n )
    [ "rvbgyo" index ] [ max ] map-reduce ;

: maximum-distance ( program -- n )
    length 6 * ;

: part-two-mathy ( program -- n )
    [ maximum-distance ] [ lost-steps ] bi - ;
