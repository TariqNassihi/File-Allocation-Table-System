#lang r7rs

;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*                                                                 *-*-
;-*-*                  Sequential Files (Shared Code)                 *-*-
;-*-*                                                                 *-*-
;-*-*                       Wolfgang De Meuter                        *-*-
;-*-*                   2010  Software Languages Lab                  *-*-
;-*-*                    Vrije Universiteit Brussel                   *-*-
;-*-*                                                                 *-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-

(define-library (sequential-file)
 (export make name delete! disk sequential-file?
         current current! buffer buffer!
         eof-tag eob-tag integer-tag decimal-tag natural-tag string-tag)
 (import (scheme base)
         (prefix (a-d disk config) disk:)
         (prefix (a-d disk file-system) fs:)
         (a-d file constants))
  (begin

 (define eof-tag 255) ; end of file
 (define eob-tag 254) ; end of block; but more stuff in the next block

;Er is geen header meer nodig, omdat de 'next' nu in de FAT kan worden gevonden.
 ;'Current' wordt nu in de eerste positie in het bufferblok bewaard.
 (define-record-type sequential-file
   (make d n b)
   sequential-file?
   (d disk)
   (n name)
   (b buffer buffer!))


 (define curr-offs 0)
 
 (define (current bffr)
   (disk:decode-fixed-natural  bffr curr-offs disk:block-idx-size))
 
 (define (current! bffr offs)
   (disk:encode-fixed-natural! bffr curr-offs disk:block-idx-size offs))  



 
 (define (delete! file)
   (define fnam (name file))
   (define fdsk (disk file))
   (define bffr (buffer fdsk))
   (define fat (fs:read-fat-block fdsk))
   (define slot (- (disk:position bffr)2))
   (fs:delete-chain! fdsk (fs:next fat (fs:find-block slot)(fs:find-offset slot) ))
   (fs:delete-block bffr)  ; delete buffer
   (fs:rm fdsk fnam))))    ; Verwijderen uit de directory