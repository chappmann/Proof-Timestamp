;; Evidence Hash Registry Smart Contract
;; A decentralized registry for storing and verifying evidence hashes with metadata

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-HASH (err u103))
(define-constant ERR-INVALID-DESCRIPTION (err u104))
(define-constant ERR-ALREADY-VERIFIED (err u105))

;; Data Variables
(define-data-var registry-paused bool false)

;; Data Maps
(define-map evidence-registry
    { evidence-hash: (buff 32) }
    {
        submitter: principal,
        timestamp: uint,
        description: (string-utf8 256),
        verified: bool,
        verifier: (optional principal)
    }
)

(define-map submitter-evidence-count
    { submitter: principal }
    { count: uint }
)

(define-map evidence-tags
    { evidence-hash: (buff 32) }
    { tags: (list 5 (string-utf8 32)) }
)

;; Read-only functions

(define-read-only (get-evidence (evidence-hash (buff 32)))
    (begin
        ;; Validate hash length
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        (ok (map-get? evidence-registry { evidence-hash: evidence-hash }))
    )
)

(define-read-only (is-evidence-registered (evidence-hash (buff 32)))
    (begin
        ;; Validate hash length
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        (ok (is-some (map-get? evidence-registry { evidence-hash: evidence-hash })))
    )
)

(define-read-only (get-submitter-count (submitter principal))
    (default-to u0 
        (get count (map-get? submitter-evidence-count { submitter: submitter }))
    )
)

(define-read-only (get-evidence-tags (evidence-hash (buff 32)))
    (begin
        ;; Validate hash length
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        (ok (map-get? evidence-tags { evidence-hash: evidence-hash }))
    )
)

(define-read-only (is-registry-paused)
    (var-get registry-paused)
)

(define-read-only (is-contract-owner (address principal))
    (is-eq address CONTRACT-OWNER)
)

(define-read-only (get-evidence-verification-status (evidence-hash (buff 32)))
    (begin
        ;; Validate hash length
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        (match (map-get? evidence-registry { evidence-hash: evidence-hash })
            evidence-data (ok (get verified evidence-data))
            ERR-NOT-FOUND
        )
    )
)

;; Private functions

(define-private (increment-submitter-count (submitter principal))
    (let
        (
            (current-count (get-submitter-count submitter))
        )
        (map-set submitter-evidence-count
            { submitter: submitter }
            { count: (+ current-count u1) }
        )
    )
)

;; Public functions

(define-public (register-evidence 
    (evidence-hash (buff 32))
    (description (string-utf8 256))
)
    (let
        (
            (existing-evidence (map-get? evidence-registry { evidence-hash: evidence-hash }))
        )
        ;; Check if registry is paused
        (asserts! (not (var-get registry-paused)) ERR-NOT-AUTHORIZED)
        
        ;; Check if hash length is valid (must be 32 bytes)
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        
        ;; Check if description is not empty
        (asserts! (> (len description) u0) ERR-INVALID-DESCRIPTION)
        
        ;; Check if evidence hash is not already registered
        (asserts! (is-none existing-evidence) ERR-ALREADY-REGISTERED)
        
        ;; Register the evidence
        (map-set evidence-registry
            { evidence-hash: evidence-hash }
            {
                submitter: tx-sender,
                timestamp: stacks-block-height,
                description: description,
                verified: false,
                verifier: none
            }
        )
        
        ;; Increment submitter count
        (increment-submitter-count tx-sender)
        
        (ok true)
    )
)

(define-public (register-evidence-with-tags
    (evidence-hash (buff 32))
    (description (string-utf8 256))
    (tags (list 5 (string-utf8 32)))
)
    (begin
        ;; Validate hash length before processing
        (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
        
        ;; First register the evidence
        (try! (register-evidence evidence-hash description))
        
        ;; Then add tags if provided
        (if (> (len tags) u0)
            (map-set evidence-tags
                { evidence-hash: evidence-hash }
                { tags: tags }
            )
            true
        )
        
        (ok true)
    )
)

(define-public (verify-evidence (evidence-hash (buff 32)))
    (let
        (
            (evidence-data (begin
                ;; Validate hash length before lookup
                (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
                (unwrap! 
                    (map-get? evidence-registry { evidence-hash: evidence-hash })
                    ERR-NOT-FOUND
                )
            ))
        )
        ;; Only contract owner can verify
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        ;; Check if already verified
        (asserts! (not (get verified evidence-data)) ERR-ALREADY-VERIFIED)
        
        ;; Update evidence as verified
        (map-set evidence-registry
            { evidence-hash: evidence-hash }
            (merge evidence-data {
                verified: true,
                verifier: (some tx-sender)
            })
        )
        
        (ok true)
    )
)

(define-public (update-evidence-description
    (evidence-hash (buff 32))
    (new-description (string-utf8 256))
)
    (let
        (
            (evidence-data (begin
                ;; Validate hash length before lookup
                (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
                (unwrap! 
                    (map-get? evidence-registry { evidence-hash: evidence-hash })
                    ERR-NOT-FOUND
                )
            ))
        )
        ;; Only the original submitter can update
        (asserts! (is-eq tx-sender (get submitter evidence-data)) ERR-NOT-AUTHORIZED)
        
        ;; Check if description is not empty
        (asserts! (> (len new-description) u0) ERR-INVALID-DESCRIPTION)
        
        ;; Update the description
        (map-set evidence-registry
            { evidence-hash: evidence-hash }
            (merge evidence-data { description: new-description })
        )
        
        (ok true)
    )
)

(define-public (toggle-registry-pause)
    (begin
        ;; Only contract owner can pause/unpause
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (var-set registry-paused (not (var-get registry-paused)))
        
        (ok (var-get registry-paused))
    )
)

;; Batch registration function
(define-public (register-multiple-evidence
    (evidence-list (list 10 { hash: (buff 32), desc: (string-utf8 256) }))
)
    (begin
        (asserts! (not (var-get registry-paused)) ERR-NOT-AUTHORIZED)
        (ok (map register-evidence-helper evidence-list))
    )
)

(define-private (register-evidence-helper (evidence { hash: (buff 32), desc: (string-utf8 256) }))
    (register-evidence (get hash evidence) (get desc evidence))
)

;; Administrative function to remove evidence (only in case of abuse)
(define-public (remove-evidence (evidence-hash (buff 32)))
    (let
        (
            (evidence-data (begin
                ;; Validate hash length before lookup
                (asserts! (is-eq (len evidence-hash) u32) ERR-INVALID-HASH)
                (unwrap! 
                    (map-get? evidence-registry { evidence-hash: evidence-hash })
                    ERR-NOT-FOUND
                )
            ))
        )
        ;; Only contract owner can remove
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        ;; Remove evidence
        (map-delete evidence-registry { evidence-hash: evidence-hash })
        (map-delete evidence-tags { evidence-hash: evidence-hash })
        
        (ok true)
    )
)