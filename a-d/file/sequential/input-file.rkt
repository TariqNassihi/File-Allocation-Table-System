#lang r7rs

;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*                                                                 *-*-
;-*-*                     Sequential Input Files                      *-*-
;-*-*                                                                 *-*-
;-*-*                       Wolfgang De Meuter                        *-*-
;-*-*                   2010  Software Languages Lab                  *-*-
;-*-*                    Vrije Universiteit Brussel                   *-*-
;-*-*                                                                 *-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-

(define-library (input-file)
  (export sequential-file? delete! name 
           ;current-offset current-offset! buffer buffer!
          open-read! rewrite! close-read! read peek has-more?)
  (import (prefix (a-d disk config) disk:)
          (prefix (a-d disk file-system) fs:)
          (a-d file sequential sequential-file)
          (scheme base))
  (begin

;de code blijft grotendeels ongewijzigd, met als belangrijkste verandering dat er geen header meer is
;en dat de current zich aan het begin van de buffer bevindt

    ;; Open een bestaande file voor lezen
    (define (open-read! disk name)
      (define bptr (fs:whereis disk name))
      (define bffr (disk:read-block disk bptr))
      (define file (make disk name bffr))
      (current! bffr disk:block-ptr-size) ;current zit nu in de buffer
      file)
  
    ;; Herschrijf het bestand
    (define (rewrite! file)
      (define fdsk (disk file))
      (define bffr (buffer file))
      (define fptr  (disk:position bffr))
      (close-read! file)
      (buffer!  file (disk:read-block fdsk fptr))
      (current! bffr disk:block-ptr-size) 
      file)
  
    ;; Sluit het bestand voor lezen
    (define (close-read! file)
      '())

    ;; Controleer of er meer gegevens in de buffer zijn
    (define (more-on-buffer? file)
      (define bffr (buffer file))
      (define offs (current bffr))
      (and (< offs disk:block-size)
           (not (or (= (disk:decode-byte bffr offs) eob-tag)
                    (= (disk:decode-byte bffr offs) eof-tag)))))
 
    ;; Controleer of er meer gegevens zijn
    (define (has-more? file)
      (define bffr (buffer file))
      (define fdsk (disk file))
      (define offset (- (disk:position bffr) 2))
      (define fat (fs:read-fat-block fdsk))
      (or (more-on-buffer? file)
          (not (fs:null-block? (fs:next fat (fs:find-block offset) (fs:find-offset offset))))))
 
    ;; Lees het volgende blok
    (define (read-next-block! file)
      (define fdsk (disk file))
      (define fat (fs:read-fat-block fdsk))
      (define bffr (buffer file))
      (define offset (- (disk:position bffr) 2))
      (define next-bptr (fs:next fat (fs:find-block offset) (fs:find-offset offset)))
      (define next-blck (disk:read-block fdsk (+ 2 next-bptr)))
      (buffer!  file next-blck)
      (current! bffr disk:block-ptr-size))
 
    ;; Voorzie bytes
    (define (supply-bytes! file)
      (define bffr (buffer file))
      (define curr (current bffr))
      (if (not (more-on-buffer? file))
          (read-next-block! file)))
 
    ;; Lees een typetag
    (define (read-type-tag file)
      (supply-bytes! file)
      (let* ((bffr (buffer file))
             (curr (current bffr))
             (ttag (disk:decode-byte bffr curr)))
        (current! bffr (+ curr 1))
        ttag))
 
    ;; Vooruitkijken naar een natuurlijk getal
    (define (peek-natural file)
      (supply-bytes! file)
      (let* ((bffr (buffer file))
             (curr (current bffr))
             (size (disk:decode-byte bffr curr)))
        (cons (disk:decode-fixed-natural bffr (+ curr 1) size) (+ 1 curr size))))
  
    ;; Vooruitkijken naar een geheel getal
    (define (peek-integer file)
      (supply-bytes! file)
      (let* ((bffr (buffer file))
             (curr (current bffr)))
        (disk:decode-arbitrary-integer bffr curr)))

    ;; Vooruitkijken naar een reëel getal
    (define (peek-real file) 
      (supply-bytes! file)
      (let* ((bffr (buffer file))
             (curr (current bffr)))
        (cons (disk:decode-real bffr curr disk:real64) (+ curr disk:real64))))
 
    ;; Bytes toevoegen aan het bestand
    (define (rollin-bytes file byts indx leng)
      (define bffr (buffer file))
      (define curr (current bffr))
      (cond ((= (bytevector-length byts) 0) ; de lege string heeft lengte nul
             curr)
            (else
             (supply-bytes! file)
             (set! curr (current bffr))
             (set! bffr (buffer file))
             (cond ((< (+ curr leng) disk:block-size) 
                    (disk:decode-bytes bffr byts curr indx leng)
                    (+ curr leng))
                   (else
                    (current! bffr disk:block-size)
                    (disk:decode-bytes bffr byts curr indx (- disk:block-size curr))
                    (rollin-bytes file byts 
                                  (+ indx (- disk:block-size curr)) 
                                  (- leng (- disk:block-size curr))))))))
 
    ;; Vooruitkijken naar een tekenreeks
    (define (peek-string file)
      (supply-bytes! file)
      (let* ((bffr (buffer file))
             (curr (current bffr))
             (leng (disk:decode-byte bffr curr)))
        (current! bffr (+ curr 1))
        (let* ((byts (make-bytevector leng))
               (cur2 (rollin-bytes file byts 0 leng)))
          (cons (utf8->string byts) cur2))))
 
    ;; Lees een waarde
    (define (read file)
      (define bffr (buffer file))
      (define curr (current bffr))
      (let* ((ttag (read-type-tag file))
             (vcur (cond ((= ttag natural-tag)
                          (peek-natural file))
                         ((= ttag integer-tag)
                          (peek-integer file))
                         ((= ttag decimal-tag)
                          (peek-real file))
                         ((= ttag string-tag)
                          (peek-string file))
                         ((= ttag eof-tag)
                          (cons '() curr))
                         (else
                          (error "unsupported type on file (read)" ttag)))))
        (current! bffr (cdr vcur))
        (car vcur)))
 
    ;; Vooruitkijken naar een waarde
    (define (peek file)
      (let* ((bffr (buffer file))
             (curr-offs (current bffr))
             (ttag (read-type-tag file))
             (res (car (cond ((= ttag natural-tag)
                              (peek-natural file))
                             ((= ttag integer-tag)
                              (peek-integer file))
                             ((= ttag decimal-tag)
                              (peek-real file))
                             ((= ttag string-tag)
                              (peek-string file))
                             ((= ttag eof-tag)
                              (cons '() curr-offs))
                             (else
                              (error "unsupported type on file (peek)" ttag))))))
        (current! bffr curr-offs)
        (buffer! file bffr)
        res))))
