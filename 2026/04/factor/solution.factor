USING:
    grouping
    io.files io.encodings.utf8
    kernel
    ranges
    sequences
    ;

IN: scratchpad


: barcode>columns ( barcode n -- columns )
    [ group ] keep
    [ CHAR: ? pad-tail ] curry map
    flip ;

: valid-column? ( column -- ? )
    CHAR: ? swap remove all-equal? ;

: valid-period? ( barcode n -- ? )
    barcode>columns [ valid-column? ] all? ;

: shortest-period ( barcode -- n )
    [ length [1..b] ] [ [ swap valid-period? ] curry ] bi
    find nip ;

: part-one ( path -- n )
    utf8 file-lines [ shortest-period ] map-sum ;

: part-two ( path -- n )
    utf8 file-contents
    CHAR: \n swap remove
    shortest-period ;
