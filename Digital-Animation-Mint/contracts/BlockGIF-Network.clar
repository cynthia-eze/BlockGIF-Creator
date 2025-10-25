;; ChainGIF Studio - Decentralized GIF Creation Platform
;; A comprehensive smart contract for creating, managing, and sharing animated 
;; GIFs on the blockchain. Users can mint GIF NFTs with custom animations, 
;; manage visibility, build social profiles, and engage through likes.
;; Features include creator monetization, social interactions, and decentralized 
;; storage of animation metadata.

;; ERROR CONSTANTS
(define-constant ERR-ONLY-CONTRACT-OWNER-CAN-ACCESS (err u100))
(define-constant ERR-ANIMATION-DOES-NOT-EXIST (err u101))
(define-constant ERR-USER-NOT-AUTHORIZED (err u102))
(define-constant ERR-DUPLICATE-ENTRY-FOUND (err u103))
(define-constant ERR-INVALID-PARAMETERS-PROVIDED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS-FOR-PAYMENT (err u105))
(define-constant ERR-PLATFORM-IS-PAUSED (err u106))
(define-constant ERR-USER-ALREADY-LIKED-THIS-ANIMATION (err u107))
(define-constant ERR-CANNOT-ACCESS-PRIVATE-ANIMATION (err u108))
(define-constant ERR-FRAME-COUNT-OUT-OF-RANGE (err u109))
(define-constant ERR-DIMENSIONS-OUT-OF-VALID-RANGE (err u110))
(define-constant ERR-TIMING-PARAMETERS-INVALID (err u111))
(define-constant ERR-USERNAME-NOT-AVAILABLE (err u112))

;; PLATFORM CONFIGURATION CONSTANTS
(define-constant CONTRACT-OWNER-ADDRESS tx-sender)
(define-constant DEFAULT-GIF-CREATION-COST-MICROSTX u1000000) ;; 1 STX
(define-constant MAXIMUM-FRAMES-PER-ANIMATION u100)
(define-constant MAXIMUM-ANIMATIONS-PER-USER u1000)
(define-constant MAXIMUM-LIKES-PER-ANIMATION u1000)
(define-constant MAXIMUM-TAGS-PER-ANIMATION u10)
(define-constant MINIMUM-FRAME-DELAY-MILLISECONDS u50)
(define-constant MAXIMUM-FRAME-DELAY-MILLISECONDS u5000)
(define-constant MINIMUM-CANVAS-DIMENSION-PIXELS u1)
(define-constant MAXIMUM-CANVAS-DIMENSION-PIXELS u2048)
(define-constant MAXIMUM-ANIMATION-TITLE-LENGTH u64)
(define-constant MAXIMUM-ANIMATION-DESCRIPTION-LENGTH u256)
(define-constant MAXIMUM-FRAME-URL-LENGTH u128)
(define-constant MAXIMUM-TAG-STRING-LENGTH u32)
(define-constant MAXIMUM-USERNAME-STRING-LENGTH u32)
(define-constant MAXIMUM-PLATFORM-FEE-MICROSTX u100000000) ;; 100 STX
(define-constant MAXIMUM-WITHDRAWAL-AMOUNT-MICROSTX u1000000000) ;; 1000 STX

;; PLATFORM STATE VARIABLES
(define-data-var global-next-animation-id uint u1)
(define-data-var platform-gif-creation-fee-microstx uint DEFAULT-GIF-CREATION-COST-MICROSTX)
(define-data-var is-platform-currently-active bool true)

;; DATA STORAGE MAPS
;; Primary storage for all animation/GIF metadata
(define-map animation-metadata-storage
  { animation-id: uint }
  {
    creator-principal-address: principal,
    gif-title-string: (string-ascii 64),
    gif-description-text: (string-ascii 256),
    animation-frame-urls: (list 100 (string-ascii 128)),
    milliseconds-per-frame: uint,
    canvas-width-pixels: uint,
    canvas-height-pixels: uint,
    block-height-at-creation: uint,
    is-publicly-visible: bool,
    content-category-tags: (list 10 (string-ascii 32)),
    cumulative-view-count: uint
  }
)

;; Tracks which animations belong to which creators
(define-map user-owned-animations-registry
  { user-principal-address: principal }
  { list-of-animation-ids: (list 1000 uint) }
)

;; Social engagement tracking for each animation
(define-map animation-engagement-data
  { animation-id: uint }
  { 
    number-of-likes: uint,
    list-of-users-who-liked: (list 1000 principal)
  }
)

;; User profile and reputation tracking
(define-map platform-user-profiles
  { user-principal-address: principal }
  {
    chosen-username-string: (string-ascii 32),
    total-gifs-created-count: uint,
    total-likes-received-count: uint,
    block-height-when-profile-created: uint,
    is-verified-creator: bool
  }
)

;; Ensures username uniqueness across platform
(define-map unique-username-to-principal-map
  { username-string: (string-ascii 32) }
  { registered-user-principal: principal }
)

;; PRIVATE VALIDATION HELPER FUNCTIONS
(define-private (is-contract-owner-calling)
  (is-eq tx-sender CONTRACT-OWNER-ADDRESS)
)

(define-private (is-platform-active-for-operations)
  (var-get is-platform-currently-active)
)

(define-private (are-animation-parameters-valid
                  (title-string (string-ascii 64)) 
                  (description-text (string-ascii 256))
                  (frame-url-list (list 100 (string-ascii 128)))
                  (frame-delay-ms uint)
                  (width-px uint)
                  (height-px uint))
  (and 
    (> (len title-string) u0)
    (<= (len title-string) MAXIMUM-ANIMATION-TITLE-LENGTH)
    (<= (len description-text) MAXIMUM-ANIMATION-DESCRIPTION-LENGTH)
    (> (len frame-url-list) u0)
    (<= (len frame-url-list) MAXIMUM-FRAMES-PER-ANIMATION)
    (>= frame-delay-ms MINIMUM-FRAME-DELAY-MILLISECONDS)
    (<= frame-delay-ms MAXIMUM-FRAME-DELAY-MILLISECONDS)
    (>= width-px MINIMUM-CANVAS-DIMENSION-PIXELS)
    (<= width-px MAXIMUM-CANVAS-DIMENSION-PIXELS)
    (>= height-px MINIMUM-CANVAS-DIMENSION-PIXELS)
    (<= height-px MAXIMUM-CANVAS-DIMENSION-PIXELS)
  )
)

(define-private (are-category-tags-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (<= (len tag-list) MAXIMUM-TAGS-PER-ANIMATION)
    (fold validate-single-tag tag-list true)
  )
)

(define-private (validate-single-tag 
                  (tag-string (string-ascii 32)) 
                  (is-valid-so-far bool))
  (and is-valid-so-far
       (> (len tag-string) u0)
       (<= (len tag-string) MAXIMUM-TAG-STRING-LENGTH))
)

(define-private (is-animation-id-valid (animation-id uint))
  (and
    (> animation-id u0)
    (< animation-id (var-get global-next-animation-id))
  )
)

(define-private (is-fee-amount-valid (fee-in-microstx uint))
  (and
    (>= fee-in-microstx u0)
    (<= fee-in-microstx MAXIMUM-PLATFORM-FEE-MICROSTX)
  )
)

(define-private (is-withdrawal-amount-valid (amount-in-microstx uint))
  (and
    (> amount-in-microstx u0)
    (<= amount-in-microstx MAXIMUM-WITHDRAWAL-AMOUNT-MICROSTX)
  )
)

(define-private (is-username-available-for-registration (desired-username (string-ascii 32)))
  (and 
    (> (len desired-username) u0)
    (<= (len desired-username) MAXIMUM-USERNAME-STRING-LENGTH)
    (is-none (map-get? unique-username-to-principal-map { username-string: desired-username }))
  )
)

;; PRIVATE DATA MANAGEMENT HELPER FUNCTIONS
(define-private (add-animation-to-user-portfolio 
                  (owner-principal principal) 
                  (new-animation-id uint))
  (let ((current-portfolio (default-to 
                            { list-of-animation-ids: (list) } 
                            (map-get? user-owned-animations-registry 
                                     { user-principal-address: owner-principal }))))
    (match (as-max-len? 
             (append (get list-of-animation-ids current-portfolio) new-animation-id) 
             u1000)
      updated-animation-list (begin
                               (map-set user-owned-animations-registry
                                 { user-principal-address: owner-principal }
                                 { list-of-animation-ids: updated-animation-list })
                               (ok true))
      ERR-INVALID-PARAMETERS-PROVIDED
    )
  )
)

(define-private (initialize-animation-engagement-tracking (new-animation-id uint))
  (begin
    (map-set animation-engagement-data
      { animation-id: new-animation-id }
      {
        number-of-likes: u0,
        list-of-users-who-liked: (list)
      }
    )
    (ok true)
  )
)

(define-private (increment-user-animation-count (creator-principal principal))
  (let ((existing-profile (default-to 
                           { 
                             chosen-username-string: "", 
                             total-gifs-created-count: u0, 
                             total-likes-received-count: u0,
                             block-height-when-profile-created: stacks-block-height,
                             is-verified-creator: false
                           } 
                           (map-get? platform-user-profiles 
                                    { user-principal-address: creator-principal }))))
    (map-set platform-user-profiles
      { user-principal-address: creator-principal }
      (merge existing-profile { 
        total-gifs-created-count: (+ (get total-gifs-created-count existing-profile) u1) 
      })
    )
    (ok true)
  )
)

;; PUBLIC FUNCTION: CREATE NEW ANIMATED GIF NFT
(define-public (create-new-animated-gif
                 (gif-title (string-ascii 64))
                 (gif-description (string-ascii 256))
                 (frame-urls (list 100 (string-ascii 128)))
                 (frame-delay-milliseconds uint)
                 (canvas-width-pixels uint)
                 (canvas-height-pixels uint)
                 (should-be-public bool)
                 (category-tags (list 10 (string-ascii 32))))
  (let (
    (assigned-animation-id (var-get global-next-animation-id))
    (required-payment-amount (var-get platform-gif-creation-fee-microstx))
  )
    ;; Validate platform status and input parameters
    (asserts! (is-platform-active-for-operations) 
              ERR-PLATFORM-IS-PAUSED)
    (asserts! (are-animation-parameters-valid 
               gif-title 
               gif-description 
               frame-urls 
               frame-delay-milliseconds 
               canvas-width-pixels 
               canvas-height-pixels) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (asserts! (are-category-tags-valid category-tags) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    
    ;; Process payment for GIF creation
    (try! (stx-transfer? 
           required-payment-amount 
           tx-sender 
           CONTRACT-OWNER-ADDRESS))
    
    ;; Store animation metadata
    (map-set animation-metadata-storage
      { animation-id: assigned-animation-id }
      {
        creator-principal-address: tx-sender,
        gif-title-string: gif-title,
        gif-description-text: gif-description,
        animation-frame-urls: frame-urls,
        milliseconds-per-frame: frame-delay-milliseconds,
        canvas-width-pixels: canvas-width-pixels,
        canvas-height-pixels: canvas-height-pixels,
        block-height-at-creation: stacks-block-height,
        is-publicly-visible: should-be-public,
        content-category-tags: category-tags,
        cumulative-view-count: u0
      }
    )
    
    ;; Initialize engagement tracking
    (unwrap-panic (initialize-animation-engagement-tracking assigned-animation-id))
    
    ;; Add to creator's portfolio
    (try! (add-animation-to-user-portfolio tx-sender assigned-animation-id))
    
    ;; Update creator statistics
    (unwrap-panic (increment-user-animation-count tx-sender))
    
    ;; Increment global ID counter
    (var-set global-next-animation-id (+ assigned-animation-id u1))
    
    (ok assigned-animation-id)
  )
)

;; PUBLIC FUNCTION: LIKE AN ANIMATION
(define-public (like-animation (target-animation-id uint))
  (let (
    (animation-data (unwrap! 
                     (map-get? animation-metadata-storage 
                              { animation-id: target-animation-id }) 
                     ERR-ANIMATION-DOES-NOT-EXIST))
    (engagement-data (default-to 
                      { number-of-likes: u0, list-of-users-who-liked: (list) } 
                      (map-get? animation-engagement-data 
                               { animation-id: target-animation-id })))
    (has-user-already-liked (is-some 
                             (index-of 
                              (get list-of-users-who-liked engagement-data) 
                              tx-sender)))
  )
    ;; Validate animation and user interaction
    (asserts! (is-animation-id-valid target-animation-id) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (asserts! (not has-user-already-liked) 
              ERR-USER-ALREADY-LIKED-THIS-ANIMATION)
    (asserts! (get is-publicly-visible animation-data) 
              ERR-CANNOT-ACCESS-PRIVATE-ANIMATION)
    
    ;; Update engagement metrics
    (map-set animation-engagement-data
      { animation-id: target-animation-id }
      {
        number-of-likes: (+ (get number-of-likes engagement-data) u1),
        list-of-users-who-liked: (unwrap! 
                                  (as-max-len? 
                                   (append (get list-of-users-who-liked engagement-data) 
                                          tx-sender) 
                                   u1000) 
                                  ERR-INVALID-PARAMETERS-PROVIDED)
      }
    )
    
    ;; Update creator's total likes received
    (let ((creator-address (get creator-principal-address animation-data))
          (creator-profile (default-to 
                           { 
                             chosen-username-string: "", 
                             total-gifs-created-count: u0, 
                             total-likes-received-count: u0,
                             block-height-when-profile-created: stacks-block-height,
                             is-verified-creator: false
                           }
                           (map-get? platform-user-profiles 
                                    { user-principal-address: creator-address }))))
      (map-set platform-user-profiles
        { user-principal-address: creator-address }
        (merge creator-profile { 
          total-likes-received-count: (+ (get total-likes-received-count creator-profile) u1) 
        })
      )
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTION: UPDATE ANIMATION VISIBILITY
(define-public (update-animation-visibility 
                 (target-animation-id uint) 
                 (new-visibility-setting bool))
  (let ((animation-data (unwrap! 
                         (map-get? animation-metadata-storage 
                                  { animation-id: target-animation-id }) 
                         ERR-ANIMATION-DOES-NOT-EXIST)))
    (asserts! (is-animation-id-valid target-animation-id) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (asserts! (is-eq tx-sender (get creator-principal-address animation-data)) 
              ERR-USER-NOT-AUTHORIZED)
    
    (map-set animation-metadata-storage
      { animation-id: target-animation-id }
      (merge animation-data { is-publicly-visible: new-visibility-setting })
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTION: INCREMENT VIEW COUNT
(define-public (record-animation-view (target-animation-id uint))
  (let ((animation-data (unwrap! 
                         (map-get? animation-metadata-storage 
                                  { animation-id: target-animation-id }) 
                         ERR-ANIMATION-DOES-NOT-EXIST)))
    (asserts! (is-animation-id-valid target-animation-id) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (asserts! (get is-publicly-visible animation-data) 
              ERR-CANNOT-ACCESS-PRIVATE-ANIMATION)
    
    (map-set animation-metadata-storage
      { animation-id: target-animation-id }
      (merge animation-data { 
        cumulative-view-count: (+ (get cumulative-view-count animation-data) u1) 
      })
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTION: CREATE USER PROFILE WITH USERNAME
(define-public (register-username (desired-username (string-ascii 32)))
  (let ((current-user-profile (default-to 
                               { 
                                 chosen-username-string: "", 
                                 total-gifs-created-count: u0, 
                                 total-likes-received-count: u0,
                                 block-height-when-profile-created: stacks-block-height,
                                 is-verified-creator: false
                               }
                               (map-get? platform-user-profiles 
                                        { user-principal-address: tx-sender }))))
    ;; Validate username availability
    (asserts! (is-username-available-for-registration desired-username) 
              ERR-USERNAME-NOT-AVAILABLE)
    
    ;; Register username
    (map-set unique-username-to-principal-map
      { username-string: desired-username }
      { registered-user-principal: tx-sender }
    )
    
    ;; Update user profile
    (map-set platform-user-profiles
      { user-principal-address: tx-sender }
      (merge current-user-profile { chosen-username-string: desired-username })
    )
    
    (ok true)
  )
)

;; ADMIN FUNCTION: UPDATE PLATFORM FEE
(define-public (set-gif-creation-fee (new-fee-in-microstx uint))
  (begin
    (asserts! (is-contract-owner-calling) 
              ERR-ONLY-CONTRACT-OWNER-CAN-ACCESS)
    (asserts! (is-fee-amount-valid new-fee-in-microstx) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (var-set platform-gif-creation-fee-microstx new-fee-in-microstx)
    (ok true)
  )
)

;; ADMIN FUNCTION: PAUSE/UNPAUSE PLATFORM
(define-public (toggle-platform-active-status)
  (begin
    (asserts! (is-contract-owner-calling) 
              ERR-ONLY-CONTRACT-OWNER-CAN-ACCESS)
    (var-set is-platform-currently-active 
             (not (var-get is-platform-currently-active)))
    (ok (var-get is-platform-currently-active))
  )
)

;; ADMIN FUNCTION: WITHDRAW PLATFORM FEES
(define-public (withdraw-platform-funds (amount-in-microstx uint))
  (begin
    (asserts! (is-contract-owner-calling) 
              ERR-ONLY-CONTRACT-OWNER-CAN-ACCESS)
    (asserts! (is-withdrawal-amount-valid amount-in-microstx) 
              ERR-INVALID-PARAMETERS-PROVIDED)
    (try! (stx-transfer? 
           amount-in-microstx 
           (as-contract tx-sender) 
           CONTRACT-OWNER-ADDRESS))
    (ok amount-in-microstx)
  )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-animation-details (animation-id uint))
  (map-get? animation-metadata-storage { animation-id: animation-id })
)

(define-read-only (get-animation-engagement-stats (animation-id uint))
  (map-get? animation-engagement-data { animation-id: animation-id })
)

(define-read-only (get-user-animation-portfolio (user-address principal))
  (map-get? user-owned-animations-registry { user-principal-address: user-address })
)

(define-read-only (get-user-profile (user-address principal))
  (map-get? platform-user-profiles { user-principal-address: user-address })
)

(define-read-only (get-current-creation-fee)
  (var-get platform-gif-creation-fee-microstx)
)

(define-read-only (get-next-animation-id)
  (var-get global-next-animation-id)
)

(define-read-only (get-platform-status)
  (var-get is-platform-currently-active)
)

(define-read-only (has-user-liked-animation 
                    (animation-id uint) 
                    (user-address principal))
  (let ((engagement-stats (map-get? animation-engagement-data 
                                   { animation-id: animation-id })))
    (match engagement-stats
      stats-found (is-some 
                   (index-of 
                    (get list-of-users-who-liked stats-found) 
                    user-address))
      false
    )
  )
)

(define-read-only (does-animation-exist (animation-id uint))
  (is-some (map-get? animation-metadata-storage { animation-id: animation-id }))
)

(define-read-only (is-username-available (username-to-check (string-ascii 32)))
  (is-none (map-get? unique-username-to-principal-map 
                    { username-string: username-to-check }))
)

(define-read-only (get-username-owner (username-string (string-ascii 32)))
  (map-get? unique-username-to-principal-map { username-string: username-string })
)