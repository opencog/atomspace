;
; persist-file.scm - Dump and read plain-text Atomese to/from a file.
;
; The AtomSpace is an in-RAM database. You just might want to sometimes
; write some of it out to disk, and save it for later; or maybe you want
; to share AtomSpace contents with other users. There are several ways
; to do this. The "best" way to do this is to use the RocksStorageNode.
; It is a full-fledged database (built on RocksDB) with all the database
; bells and whistles.  Unfortunately, it is not "human-readable"; the
; file format used by RocksDB is binary.
;
; This demo illustrates how to dump plain-text Atomese to a file, and
; to read it back in again.  The `FileStorageNode` implements a subset
; of the `StorageNode` API that is suitable for flat files.  The file
; format is just the Atomese subset of scheme, and reading and writing
; Atomese directly is much faster than doing it through the scheme
; interpreter.  See `persist-store.scm` for a demo of additional
; `StorageNode` features, such as storing individual Atoms and Values.
;
(use-modules (opencog) (opencog persist) (opencog persist-file))

; Place some atoms into the AtomSpace
(cog-set-value! (Concept "asdf") (Predicate "my key") (FloatValue 0.42 0.24))
(List (Concept "cat") (Concept "dog"))

; Take a look at what is in the AtomSpace
(cog-prt-atomspace)

; Write the entire contents of the AtomSpace to a file.
(define wfsn (FileStorageNode "/tmp/x.scm"))
(cog-set-value! wfsn (*-open-*))
(cog-set-value! wfsn (*-store-atomspace-*) (cog-atomspace))
(cog-set-value! wfsn (*-close-*))

; Erase the entire AtomSpace
(cog-atomspace-clear)

; Verify that the AtomSpace is empty.
(cog-prt-atomspace)

; Load the AtomSpace back from the file.
(define rfsn (FileStorageNode "/tmp/x.scm"))
(cog-set-value! rfsn (*-open-*))
(cog-set-value! rfsn (*-load-atomspace-*) (cog-atomspace))
(cog-set-value! rfsn (*-close-*))

; Verify that everything loaded.
(cog-prt-atomspace)

; Verify that the Value on the Concept was restored as well.
(cog-value (Concept "asdf") (Predicate "my key"))

; --------------------------
; That's all for now.
