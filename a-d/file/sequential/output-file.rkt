#lang r7rs

;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*                                                                 *-*-
;-*-*                    Sequential Output Files                      *-*-
;-*-*                                                                 *-*-
;-*-*                        Wolfgang De Meuter                       *-*-
;-*-*                   2010  Software Languages Lab                  *-*-
;-*-*                    Vrije Universiteit Brussel                   *-*-
;-*-*                                                                 *-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-
;-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-*-


(define-library (output-file)
  (export new sequential-file? delete! name disk
          current current! buffer buffer!
          open-write! close-write! reread! write!)

  (import (prefix (a-d disk config) disk:)
          (prefix (a-d disk file-system) fs:)
          (a-d file sequential sequential-file)
          (scheme base))

(begin



;code blijft grotendeels ongewijzigd, met als belangrijkste verandering dat er geen header meer is
;en dat de current zich aan het begin van de buffer bevindt. 



  
  ;; Definieer een nieuw bestand en initialiseer het
  (define (new disk name)
    (define fat (fs:read-fat-block disk))
    (define bffr (fs:new-block disk))
    (define bffr-blck (disk:read-block disk bffr))
    (define file (make disk name bffr-blck))  
    (fs:mk disk name bffr)
    (let ((fat2 (fs:read-fat-block disk)))   
      (fs:set-next! fat2 (fs:find-block (- bffr 2))(fs:find-offset (- bffr 2)) 0)
      (fs:write-fat-block! fat2 disk)
      (current! bffr-blck disk:block-ptr-size) ;;current zit nu in de buffer en init het op 1
      (disk:write-block! bffr-blck))
    file)

  
;; Open een bestaand bestand om te schrijven
  (define (open-write! disk name)
    (define bptr (fs:whereis disk name))
    (define bffr (disk:read-block disk bptr))
    (define file (make disk name bffr))
    (current! bffr disk:block-ptr-size)
    file)

 ;; Bepaal het aantal vrije bytes in het huidige blok
  (define (block-bytes-free file)
    (define bffr (buffer file))
    (define curr (current bffr))
    (- disk:block-size curr))

  ;; Sluit het bestand voor schrijven
  (define (close-write! file)
    (define bffr (buffer file))
    (define fdsk (disk file))
    (define fat (fs:read-fat-block fdsk))
    (define offset (- (disk:position bffr) 2))
    (if (> (block-bytes-free file) 0)
        (disk:encode-byte! bffr (current bffr) eof-tag))
;; Verwijder de overgebleven blokken in het bestand
    (let ((rest-list (fs:next fat (fs:find-block offset) (fs:find-offset offset))))
      (if (not (zero? rest-list))
        (fs:delete-chain! fdsk rest-list)))
    (disk:write-block! bffr))


  (define (reread! file)
    (define fdsk (disk file))
    (define bffr (buffer file))
    (define fptr (disk:position buffer))
    (close-write! file)
  ;; Lees het blok en stel de huidige pointer in
    (buffer!  file (disk:read-block fdsk fptr))
    (current! bffr disk:block-ptr-size)
    file)


  (define (provide-next-block! file)
    (define fdsk (disk file))
    (define bffr (buffer file))
    (define bffr-ofs (-(disk:position bffr)2))
    (define fat (fs:read-fat-block fdsk))
    (define next (cond ((fs:null-block? (fs:next fat (fs:find-block bffr-ofs)(fs:find-offset bffr-ofs)))
                        (let ((newb (fs:new-block fdsk))
                              (fat (fs:read-fat-block fdsk)))
                          ; Werk de FAT bij voor het nieuwe blok
                          (fs:set-next! fat (fs:find-block bffr-ofs)(fs:find-offset bffr-ofs) (- newb 2))
                          (fs:set-next! fat (fs:find-block (- newb 2))(fs:find-offset  (- newb 2)) 0)
                          (fs:write-fat-block! fat disk)
                          (disk:write-block! bffr)
                          newb))
                       (else
                        (disk:write-block! bffr)
                        (disk:read-block fdsk (fs:next fat (fs:find-block bffr-ofs)(fs:find-offset bffr-ofs))))))
    ; Werk de buffer bij met het volgende blok
    (buffer!  file (if (not (disk:block? next))
                       (disk:read-block fdsk next)
                       next))
    ;Sla de "volgende" pointer over
    (current! bffr disk:block-ptr-size))


  (define (claim-bytes! file nmbr)
    (define bffr (buffer file))
    (define curr (current bffr))
    (when (< (block-bytes-free file) nmbr)
      (if (not (= curr disk:block-size))
          (disk:encode-byte! bffr curr eob-tag)) ; Past niet in het huidige blok, sla de rest over
      (provide-next-block! file)))

;; Schrijf een typetag naar het bestand

  (define (write-type-tag file ttag)
    (claim-bytes! file 1)
    (let* ((bffr (buffer file))
           (curr (current bffr)))
      (disk:encode-byte! bffr curr ttag)
      (current! bffr (+ curr 1))))

 
;; Schrijf een natuurlijk getal naar het bestand
  (define (write-natural file nmbr)
    (claim-bytes! file (+ (disk:natural-bytes nmbr) 1))
    (let* ((bffr (buffer file))
           (curr (current bffr)))
      (disk:encode-byte! bffr curr (disk:natural-bytes nmbr))
      (disk:encode-fixed-natural! bffr (+ curr 1) (disk:natural-bytes nmbr) nmbr)
      (current! bffr (+ curr 1 (disk:natural-bytes nmbr)))))

;; Schrijf een geheel getal naar het bestand

  (define (write-integer file nmbr)
    (claim-bytes! file (+ (disk:integer-bytes nmbr) 1))
    (let* ((bffr (buffer file))
           (curr (current bffr)))
      (current! bffr (+ curr (disk:encode-arbitrary-integer! bffr curr nmbr)))))

 
;; Schrijf een reëel getal naar het bestand
  (define (write-real file nmbr)
    (claim-bytes! file disk:real64)
    (let* ((bffr (buffer file))
           (curr (current bffr)))        
      (current! bffr (+ curr (disk:encode-real! bffr curr disk:real64 nmbr)))))

  
  (define (rollout-bytes file byts indx)
    (when (< indx (bytevector-length byts))
      (claim-bytes! file 1)
      (let* ((bffr (buffer file))
             (curr (current bffr))
             (free (block-bytes-free file)))
        (cond ((< (- (bytevector-length byts) indx) free)
               (disk:encode-bytes! bffr byts curr indx (- (bytevector-length byts) indx) )
               (current! bffr (+ curr (- (bytevector-length byts) indx))))
              (else
               (disk:encode-bytes! bffr byts curr indx free)
               (current! bffr disk:block-size)
               (rollout-bytes file byts (+ indx free)))))))

  
 ;; Schrijf een tekenreeks naar het bestand
  (define (write-string file strg)
    (claim-bytes! file 1) 
    (let* ((bffr (buffer file))
           (curr (current bffr))   
           (byts (string->utf8 strg)))
      (disk:encode-byte! bffr curr (bytevector-length byts))
      (current! bffr (+ curr 1))
      (rollout-bytes file byts 0)))

 
  (define (natural? x)
    (and (integer? x) 
         (>= x 0)))

 
;; Schrijf een waarde naar het bestand
  (define (write! file sval)
    (cond ((natural? sval)
           (write-type-tag file natural-tag)
           (write-natural file (exact sval))) ; (natural 2.0) = #t
          ((integer? sval)
           (write-type-tag file integer-tag)
           (write-integer  file (exact sval))) ; (integer? 2.0) = #t
          ((real? sval)
           (write-type-tag file decimal-tag)
           (write-real     file sval))
          ((string? sval)
           (write-type-tag file string-tag)
           (write-string   file sval))
          (error "unsupported type (write!)" sval)))))




