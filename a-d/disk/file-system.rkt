#lang r7rs




(define-library (file-system)
  
  (export format! new-block delete-block delete-chain!
          write-fat-block! read-fat-block directory
          next set-next! null-block? null-block filename-size
          mk ls rm whereis find-block find-offset)

(import (scheme base)
        (scheme write)
        (a-d file constants)
        (prefix (a-d disk config) disk:))


(begin


;;organistatie van de fat


(define null-block 0)



(define fat-size
  (ceiling (/ disk:disk-size disk:block-size))) ;Het aantal benodigde blokken voor de FAT



(define fat-bptr 0)
(define dir-offset 0)
(define free-offset 1)


(define (read-fat-block disk) ; Lees de eerste 'fat-size' blokken en plaats deze in een vector
  (let loop ((size 0)
             (fat-block (make-vector fat-size)))
    (if (= size fat-size)
        fat-block
        (begin
          (vector-set! fat-block size (disk:read-block disk size))
          (loop (+ size 1) fat-block)))))



(define (write-fat-block! fat disk) ;Doorloop alle blokken van de FAT en schrijf elk blok naar de schijf.
  (let loop ((block 0))
    (if (< block fat-size)
        (begin
          (disk:write-block!  (vector-ref fat block))
          (loop (+ block 1))))))




  
(define (valid-slot? slot)
  (and (integer? slot) (>= slot 0) (< slot (* fat-size disk:block-size))))


(define (null-block? bptr)
  (= bptr null-block))


(define (find-block slot)
  ;; Berekent en retourneert het bloknummer dat het gegeven slot bevat.
  (quotient slot disk:block-size))
    
(define (has-next? blck fat)
  (not (null-block? (next fat blck dir-offset))))

(define (find-offset slot)
  ;Zet het slot om naar een offset binnen een blok in plaats van een offset binnen het volledige FAT
  (- slot (* (find-block slot) disk:block-size)))


(define (free-list fat) ;geef de eerste slot van de free-list terug
  (disk:decode-fixed-natural (vector-ref fat 0) free-offset disk:block-ptr-size))

(define (free-list! fat blck) ;Update de kop van de vrije lijst
  (disk:encode-fixed-natural! (vector-ref fat 0) free-offset disk:block-ptr-size blck))

(define (directory fat)  ;geef de eerste slot van de directory-list terug
  (disk:decode-fixed-natural (vector-ref fat 0) dir-offset disk:block-ptr-size))



(define (directory! fat blck) ;zet een nieuwe block in de directory
  (let*
      ((dir (directory fat))
       (slot (if (zero? blck) ;Elk bloknummer heeft offset in de fat: het blok verminderd met 2 
                 0
                 (- blck 2))) 
       (block (find-block slot))); Zoek in welk blok van de FAT het opgegeven slot zich bevindt
    (disk:encode-fixed-natural! (vector-ref fat dir-offset) dir-offset disk:block-ptr-size slot)
    (disk:encode-fixed-natural! (vector-ref fat block) (find-offset slot) disk:block-ptr-size dir))
  (write-fat-block! fat blck))




(define (next fat block slot) ; Geef aan waar de slot van het volgende blok zich bevindt in de FAT
  (if (valid-slot? slot)
      (disk:decode-fixed-natural (vector-ref fat block) slot disk:block-ptr-size)
      (error "Invalid block numbers in FAT.")))
 
(define (set-next! fat block slot next); Wijzig de slotwaarde van het volgende blok naar de waarde 'next'
  (if (and (valid-slot? slot) (valid-slot? next))
      (disk:encode-fixed-natural! (vector-ref fat block) slot disk:block-ptr-size next)
      (error "Invalid block numbers in FAT.")))


(define (format! disk)
  (define fat (read-fat-block disk))
  (directory! fat null-block) ; in het begin is de directory leeg
  (free-list! fat (+ 1 free-offset)) ; eerste element vcan de free-list is de volgende slot
  
  (let high-level-format ; Initialiseert de vrije lijst met alle slots.
    ((slot 2)
     (block-cntr 0)
     (block-offset 2))
    (if (= slot (- disk:disk-size 1))
        (begin
          (set-next! fat block-cntr block-offset 0) ; laaste slot aanduiden met 0 (geen next)
          (disk:write-block! (vector-ref fat block-cntr)))
        (begin
          (set-next! fat block-cntr block-offset (+ slot 1))
          (cond
            ((= block-offset (- disk:block-size 1))
             (disk:write-block! (vector-ref fat block-cntr))
             (high-level-format (+ slot 1) (+ block-cntr 1) 0)) ;; einde van een block
            (else
             (high-level-format (+ slot 1) block-cntr (+ block-offset 1)))))))
  disk)

   


(define (new-block disk)
  (let* ((fat (read-fat-block disk)) ; Lees het FAT-blok
         (freelist-begin (free-list fat))) ; Bepaal het begin van de vrije lijst in het FAT

    (if (zero? freelist-begin)
        (error "No free blocks available in FAT.")
        (begin
          (let ((new-block freelist-begin)
                (next-free (next fat 0 freelist-begin)))
            (set-next! fat 0 freelist-begin 0) 
            (free-list! fat next-free)     ; Werk het FAT bij om naar het volgende vrije blok te verwijzen        
            (write-fat-block! fat disk)      ; Schrijf het bijgewerkte FAT terug naar de schijf
            (+ 2 new-block))))))



(define (delete-block block)
  (let* ((disk (disk:disk block))
         (fat (read-fat-block disk))
         (freelist (free-list fat))
         (dptr (directory fat))
         (slot (- (disk:position block)2)))
    
    (if (not (valid-slot? slot))
        (error "Invalid block number.")
        (begin
          (set-next! fat 0 dir-offset (next fat (find-block dptr)(find-offset dptr)))
          (set-next! fat (find-block slot)(find-offset slot)  freelist)
          (free-list! fat slot) ; Werk de kop van de vrije lijst bij zodat deze verwijst naar het gedesallocserde blok

          (write-fat-block! fat disk)))))


    (define (delete-chain! disk bptr)
      (unless (null-block? fat-size)
        (let* ((blck (disk:read-block disk bptr))
               (slot (- bptr 2))
               (fat (read-fat-block disk))
               (next (next fat (find-block bptr) slot)))
          (delete-block blck)
          (delete-chain! disk (+ 2 next)))))



;; directory


(define (cap-name name)
  (if (> (string-length name) filename-size)
      (substring name 0 filename-size)
      name))

(define filename-size 10)

(define sentinel-filename (utf8-sentinel-for filename-size))

(define slot-size   (+ filename-size disk:block-ptr-size))


(define (dir-name/bptr! blck slot name bptr)
  (define offn (+ disk:block-ptr-size (* slot slot-size)) )
  (define offp (+ disk:block-ptr-size (* slot slot-size) filename-size))
  (disk:encode-string! blck offn filename-size name)
  (disk:encode-fixed-natural! blck offp disk:block-ptr-size bptr))

(define (dir-name blck slot)
  (define offn (+ disk:block-ptr-size (* slot slot-size)))
  (disk:decode-string blck offn filename-size))

(define (dir-bptr blck slot)
  (define offp (+ disk:block-ptr-size (* slot slot-size) filename-size))
  (disk:decode-fixed-natural blck offp disk:block-ptr-size))

(define nr-of-dir-slots (quotient disk:block-size slot-size))

(define (at-end? slot)
  (= slot nr-of-dir-slots))


(define (empty-slot? blck slot)
  (string=? sentinel-filename (dir-name blck slot)))


(define (fresh-block! disk next! fat)
  (define next (new-block disk))  ; neem een nieuw blok en haal het bloknummer op
  (define slot (- next 2))
  (define block-offset (find-block slot))
  (define blck (disk:read-block disk next))
  (do ((slot 0 (+ slot 1)))
    ((at-end?  slot)
     (next! next)
     blck)  
    (dir-name/bptr! blck slot sentinel-filename null-block)))
  

(define (mk disk name bptr)
  (define fat (read-fat-block disk))
  (define new! (lambda (newb)
                 (let ((fat (read-fat-block disk)))
                   (directory! fat newb))))
  (let loop-dir
    ((dptr (directory fat)))
    (let ((blck (if (null-block? dptr)
                    (fresh-block! disk new! fat) ;maak nieuwe directory als er geen was of geen plaats is in de anderen
                    (disk:read-block disk (+ 2 dptr)))));anders lees het directory
      (let loop-block ;;zoek een lege slot in het directory
        ((slot 0))
        (cond ((at-end? slot)
               (loop-dir (next fat (find-block dptr) (find-offset dptr)))) ; geen slot vrij, loop met volgende blok in het directory list
              ((empty-slot? blck slot) ;slot gevonden
               (dir-name/bptr! blck slot name bptr)
               (disk:write-block! blck))
              (else
               (loop-block (+ slot 1))))))))  


  
(define (ls disk)
  (define fat (read-fat-block disk))
  (define bptr (directory fat))
  (if (null-block? bptr)
      '()
      (let traverse-dir
        ((blck (disk:read-block disk (+ 2 bptr))) ;;eerste blok van het directory
         (slot 0)
         (curr bptr))
        
        (let ((next-ofs (next fat (find-block curr) (find-offset curr))))          
          (cond ((at-end? slot)
                 (if (not (zero? next-ofs)) ;test als het de laatste directory-block is      
                      (traverse-dir (disk:read-block disk (+ 2 next-ofs)) 0 next-ofs ) ;;loop met volgende block in het directory list
                     '()))
                ((empty-slot? blck slot)
                 (traverse-dir blck (+ slot 1) curr))
                (else ; file gevonden
                 (cons (cons (dir-name blck slot) (dir-bptr blck slot))
                       (traverse-dir blck (+ slot 1) curr))))))))

(define (maybe-delete-block! fat blck slot next! dptr) 
  (cond 
    ((at-end? slot)
     ; Het blok lijkt volledig leeg te zijn, verwijder die van het directory lijst
     (next! (next fat (find-block (- (disk:position blck)2)) dptr))
     (delete-block blck))
    ((empty-slot? blck slot) 
     (maybe-delete-block! fat blck (+ slot 1) next! dptr))))


(define (rm disk name)
  (define fat (read-fat-block disk))
  (define nxt! (lambda (next) 
                 (directory! fat next)))
  (set! name (cap-name name))
  (let loop-dir
    ((bptr (directory fat)))
    (let ((blck (if (null-block? bptr) ; niet gevonden in alle blokken van het directory lijst
                    (error "file not found (rm)" name)
                    (disk:read-block disk (+ 2 bptr)))))
      (let loop-block
        ((slot 0)
         (seen #f))
        (cond ((at-end? slot) ;file zit niet in deze blok, loop met volgende blok
               (loop-dir (next fat (find-block bptr) (find-offset  bptr))))
              ((empty-slot? blck slot)
               (loop-block (+ slot 1) seen))
              ((string=? name (dir-name blck slot)) ;file gevonden
               (dir-name/bptr! blck slot sentinel-filename null-block)
               (disk:write-block! blck)     
               (if (not seen) ;check als heel het blok weg moet
                   (maybe-delete-block! fat blck slot nxt! (next fat (find-block bptr) (find-offset bptr)))))
              (else
               (loop-block (+ slot 1) #t)))))))



(define (whereis disk name)
  (define fat (read-fat-block disk))
  (define bptr (directory fat))
  (set! name (cap-name name))
  (if (null-block? bptr)
      0
      (let traverse-dir 
        ((blck (disk:read-block disk (+ 2 bptr)))
         (slot 0))
        (cond ((at-end? slot)
               (if (has-next? bptr fat) ;file zit niet in deze blok, loop met volgende blok
                   (traverse-dir (disk:read-block disk (+ 2(next fat (find-block slot) (find-offset  slot)))))
                   null-block))
              ((string=? name (dir-name blck slot)) ;file gevonden
               (dir-bptr blck slot))
              (else
               (traverse-dir blck (+ slot 1)))))))))

  
