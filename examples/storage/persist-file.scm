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
; Two AtomSpaces are used.  The main AtomSpace holds the data that is
; saved and restored.  A second AtomSpace holds only the FileStorage
; directives, so that the dump contains the data alone, without the
; storage machinery mixed in with it.
;
(use-modules (opencog) (opencog persist) (opencog persist-file))

; Create the two AtomSpaces: one for the data, and one for the storage
; directives.  Note that creating an AtomSpace also places a marker
; node for it into the current AtomSpace; both markers land in the
; AtomSpace that guile starts up in, which this demo never uses.
(define data-as (cog-new-atomspace))
(define storage-as (cog-new-atomspace))

; Switch over to the data space, and place some atoms into it.
(cog-set-atomspace! data-as)

; Attach a Value to the Concept.  The pure-Atomese form
; (SetValue ... (FloatValue ...)) is not legal, because a FloatValue
; is a Value, and only Atoms may appear inside a link.  So this one
; line uses cog-set-value! instead.
(cog-set-value! (Concept "asdf") (Predicate "my key") (FloatValue 0.42 0.24))
(List (Concept "cat") (Concept "dog"))

; Take a look at what is in the AtomSpace
(cog-prt-atomspace)

; Switch over to the storage space, and write the entire contents of
; the data space to a file.  The file is opened in append mode, so
; erase any previous contents first; otherwise, the dumps of previous
; runs would pile up in the file, and would be read back in below.
; A SetValue with two arguments sets a VoidValue, which is what the
; *-open-* and *-erase-* messages expect.
(cog-set-atomspace! storage-as)
(define wfsn (FileStorageNode "/tmp/x.scm"))
(Trigger (SetValue wfsn (*-open-*)))
(Trigger (SetValue wfsn (*-erase-*)))

; Store the data space.  The AtomSpace to be stored is the third
; argument of the SetValue.
(Trigger (SetValue wfsn (*-store-atomspace-*) data-as))
(Trigger (SetValue wfsn (*-close-*)))

; Erase the data space.
(cog-set-atomspace! data-as)
(cog-atomspace-clear)

; Verify that the AtomSpace is empty.
(cog-prt-atomspace)

; Load the data space back from the file, again using the storage space.
(cog-set-atomspace! storage-as)
(define rfsn (FileStorageNode "/tmp/x.scm"))
(Trigger (SetValue rfsn (*-open-*)))
(Trigger (SetValue rfsn (*-load-atomspace-*) data-as))
(Trigger (SetValue rfsn (*-close-*)))

; Verify that everything loaded, back in the data space.
(cog-set-atomspace! data-as)
(cog-prt-atomspace)

; Verify that the Value on the Concept was restored as well.
(Trigger (ValueOf (Concept "asdf") (Predicate "my key")))

; --------------------------
; That's all for now.
