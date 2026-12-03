USING:
    grouping
    kernel
    math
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
