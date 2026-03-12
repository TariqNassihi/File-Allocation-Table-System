#lang r7rs

(import (prefix (a-d disk config) disk:)
         (prefix (a-d disk file-system) fs:)
         (a-d file sequential sequential-file)
         (prefix (a-d file sequential output-file) out:)
         (prefix (a-d file sequential input-file) in:)
          (scheme base)
          (scheme write))

(define d (disk:new "My Computer"))
(fs:format! d)

(define fat (fs:read-fat-block d))
(display fat) (newline)(newline)
;In het begin is de directory leeg en bevinden alle slots zich in de free-list."


(define f (out:new d "TestFile"))
(out:write! f 3.14)
(out:write! f 42)
(out:write! f "Done!") 
(out:close-write! f)

(set! f (in:open-read! d "TestFile"))
(display "elementen in het Tetsfile")(newline)
(display (in:read f))(newline)
(display (in:read f))(newline)
(display (in:read f))(newline)(newline)
(in:close-read! f)

(display "FAT na het maken van een eerste file") (newline)
(define fat1 (fs:read-fat-block d))
(display fat1) (newline)(newline)

;; directory bestaat uit één block: slot 3 = block 5
;; free-list begint vanaf slot 4 (block 6)
;; in slot 2 zit er de buffer van het Testfile

(display "FAT na het maken van een 2de file") (newline)
(define f2 (out:new d "TestFile2"))
(define fat2 (fs:read-fat-block d))
(display fat2) (newline)

;;Slot 4 is verwijderd uit de free-list en is nu toegewezen aan het blok van Test-file2.














