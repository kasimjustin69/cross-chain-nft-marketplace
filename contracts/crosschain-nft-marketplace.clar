;; Cross-Chain NFT Marketplace
;; A comprehensive multi-blockchain NFT trading platform with advanced features

;; =============================================================================
;; CONSTANTS & ERROR CODES
;; =============================================================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_INVALID_INPUT (err u1002))
(define-constant ERR_NFT_NOT_FOUND (err u1003))
(define-constant ERR_LISTING_NOT_FOUND (err u1004))
(define-constant ERR_AUCTION_NOT_FOUND (err u1005))
(define-constant ERR_BID_TOO_LOW (err u1006))
(define-constant ERR_AUCTION_ENDED (err u1007))
(define-constant ERR_AUCTION_NOT_ENDED (err u1008))
(define-constant ERR_INSUFFICIENT_FUNDS (err u1009))
(define-constant ERR_ALREADY_LISTED (err u1010))
(define-constant ERR_BRIDGE_NOT_AUTHORIZED (err u1011))
(define-constant ERR_INVALID_CHAIN (err u1012))
(define-constant ERR_ROYALTY_TOO_HIGH (err u1013))
(define-constant ERR_COLLECTION_NOT_FOUND (err u1014))
(define-constant ERR_OFFER_NOT_FOUND (err u1015))

;; Marketplace Constants
(define-constant MARKETPLACE_FEE u250) ;; 2.5%
(define-constant MAX_ROYALTY u1000) ;; 10%
(define-constant MIN_AUCTION_DURATION u144) ;; ~1 day in blocks
(define-constant MAX_AUCTION_DURATION u4320) ;; ~30 days in blocks
(define-constant AUCTION_EXTENSION u10) ;; blocks to extend auction on late bid

;; Listing Types
(define-constant LISTING_TYPE_FIXED_PRICE "fixed-price")
(define-constant LISTING_TYPE_AUCTION "auction")
(define-constant LISTING_TYPE_OFFER "offer")

;; Auction Types
(define-constant AUCTION_TYPE_ENGLISH "english")
(define-constant AUCTION_TYPE_DUTCH "dutch")
(define-constant AUCTION_TYPE_RESERVE "reserve")

;; Chain IDs
(define-constant CHAIN_STACKS u1)
(define-constant CHAIN_ETHEREUM u2)
(define-constant CHAIN_POLYGON u3)
(define-constant CHAIN_SOLANA u4)
(define-constant CHAIN_BITCOIN u5)

;; =============================================================================
;; DATA VARIABLES
;; =============================================================================

(define-data-var next-nft-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-auction-id uint u1)
(define-data-var next-offer-id uint u1)
(define-data-var next-collection-id uint u1)
(define-data-var total-volume uint u0)
(define-data-var marketplace-fee-pool uint u0)
(define-data-var platform-paused bool false)

;; =============================================================================
;; NFT DEFINITION
;; =============================================================================

(define-non-fungible-token crosschain-nft uint)

;; =============================================================================
;; HELPER FUNCTIONS (defined early)
;; =============================================================================

;; Calculate marketplace fee
(define-private (calculate-marketplace-fee (price uint))
    (/ (* price MARKETPLACE_FEE) u10000))

;; Calculate royalty fee
(define-private (calculate-royalty-fee (price uint) (royalty-percentage uint))
    (/ (* price royalty-percentage) u10000))

;; Validate royalty percentage
(define-private (is-valid-royalty (percentage uint))
    (<= percentage MAX_ROYALTY))

;; Update platform statistics
(define-private (update-platform-stats (stat-name (string-ascii 32)) (increment uint))
    (let ((current-value (default-to u0 (map-get? platform-stats stat-name))))
        (map-set platform-stats stat-name (+ current-value increment))
        (ok true)))

;; =============================================================================
;; DATA MAPS
;; =============================================================================

;; NFT Metadata and Properties
(define-map nft-metadata uint {
    token-uri: (string-ascii 256),
    name: (string-ascii 64),
    description: (string-ascii 256),
    image: (string-ascii 256),
    attributes: (string-ascii 1024),
    collection-id: uint,
    creator: principal,
    royalty-percentage: uint,
    royalty-recipient: principal,
    mint-block: uint,
    cross-chain-origin: uint,
    original-chain-id: (string-ascii 32),
    ipfs-hash: (string-ascii 64)
})

;; Collections
(define-map collections uint {
    name: (string-ascii 64),
    description: (string-ascii 256),
    creator: principal,
    symbol: (string-ascii 16),
    base-uri: (string-ascii 256),
    royalty-percentage: uint,
    royalty-recipient: principal,
    total-supply: uint,
    verified: bool,
    created-at: uint,
    social-links: (string-ascii 512)
})

;; Fixed Price Listings
(define-map listings uint {
    nft-id: uint,
    seller: principal,
    price: uint,
    currency: (string-ascii 16),
    expires-at: uint,
    active: bool,
    created-at: uint,
    private-sale: bool,
    allowed-buyer: (optional principal)
})

;; Auction Listings
(define-map auctions uint {
    nft-id: uint,
    seller: principal,
    auction-type: (string-ascii 16),
    starting-price: uint,
    reserve-price: (optional uint),
    current-bid: uint,
    highest-bidder: (optional principal),
    currency: (string-ascii 16),
    starts-at: uint,
    ends-at: uint,
    bid-increment: uint,
    active: bool,
    finalized: bool
})

;; Auction Bids
(define-map auction-bids { auction-id: uint, bidder: principal } {
    amount: uint,
    timestamp: uint,
    refunded: bool
})

;; Offers
(define-map offers uint {
    nft-id: uint,
    offerer: principal,
    amount: uint,
    currency: (string-ascii 16),
    expires-at: uint,
    active: bool,
    created-at: uint
})

;; Cross-Chain Bridge Information
(define-map bridge-validators principal {
    authorized: bool,
    stake: uint,
    reputation: uint,
    last-activity: uint
})

;; Cross-Chain Transfer Records
(define-map cross-chain-transfers uint {
    nft-id: uint,
    from-chain: uint,
    to-chain: uint,
    sender: principal,
    recipient: (string-ascii 64),
    status: (string-ascii 16),
    initiated-at: uint,
    completed-at: (optional uint),
    validator-confirmations: uint,
    required-confirmations: uint
})

;; Trading History
(define-map trade-history uint {
    nft-id: uint,
    seller: principal,
    buyer: principal,
    price: uint,
    currency: (string-ascii 16),
    marketplace-fee: uint,
    royalty-fee: uint,
    trade-type: (string-ascii 16),
    timestamp: uint,
    block-height: uint
})

;; User Profiles and Statistics
(define-map user-profiles principal {
    username: (string-ascii 32),
    bio: (string-ascii 256),
    avatar-url: (string-ascii 256),
    social-links: (string-ascii 512),
    verified: bool,
    created-nfts: uint,
    owned-nfts: uint,
    total-sales: uint,
    total-purchases: uint,
    reputation-score: uint
})

;; Platform Statistics
(define-map platform-stats (string-ascii 32) uint)

;; =============================================================================
;; NFT MANAGEMENT FUNCTIONS
;; =============================================================================

;; Mint NFT
(define-public (mint-nft
    (recipient principal)
    (token-uri (string-ascii 256))
    (name (string-ascii 64))
    (description (string-ascii 256))
    (image (string-ascii 256))
    (attributes (string-ascii 1024))
    (collection-id uint)
    (royalty-percentage uint)
    (royalty-recipient principal)
    (ipfs-hash (string-ascii 64)))
    (let ((nft-id (var-get next-nft-id)))
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-valid-royalty royalty-percentage) ERR_ROYALTY_TOO_HIGH)
        
        ;; Mint NFT
        (try! (nft-mint? crosschain-nft nft-id recipient))
        
        ;; Set metadata
        (map-set nft-metadata nft-id {
            token-uri: token-uri,
            name: name,
            description: description,
            image: image,
            attributes: attributes,
            collection-id: collection-id,
            creator: tx-sender,
            royalty-percentage: royalty-percentage,
            royalty-recipient: royalty-recipient,
            mint-block: stacks-block-height,
            cross-chain-origin: CHAIN_STACKS,
            original-chain-id: "stacks-mainnet",
            ipfs-hash: ipfs-hash
        })
        
        ;; Update collection supply if collection exists
        (match (map-get? collections collection-id)
            collection (map-set collections collection-id
                (merge collection { total-supply: (+ (get total-supply collection) u1) }))
            true) ;; Collection doesn't exist, continue
        
        ;; Update user profile
        (match (map-get? user-profiles tx-sender)
            profile (map-set user-profiles tx-sender
                (merge profile { created-nfts: (+ (get created-nfts profile) u1) }))
            (map-set user-profiles tx-sender {
                username: "",
                bio: "",
                avatar-url: "",
                social-links: "",
                verified: false,
                created-nfts: u1,
                owned-nfts: u0,
                total-sales: u0,
                total-purchases: u0,
                reputation-score: u100
            }))
        
        (var-set next-nft-id (+ nft-id u1))
        (unwrap-panic (update-platform-stats "total-nfts" u1))
        
        (ok nft-id)))

;; Transfer NFT
(define-public (transfer-nft (nft-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) ERR_NOT_AUTHORIZED)
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (try! (nft-transfer? crosschain-nft nft-id sender recipient))
        (ok true)))

;; =============================================================================
;; COLLECTION MANAGEMENT
;; =============================================================================

;; Create Collection
(define-public (create-collection
    (name (string-ascii 64))
    (description (string-ascii 256))
    (symbol (string-ascii 16))
    (base-uri (string-ascii 256))
    (royalty-percentage uint)
    (royalty-recipient principal)
    (social-links (string-ascii 512)))
    (let ((collection-id (var-get next-collection-id)))
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-valid-royalty royalty-percentage) ERR_ROYALTY_TOO_HIGH)
        
        (map-set collections collection-id {
            name: name,
            description: description,
            creator: tx-sender,
            symbol: symbol,
            base-uri: base-uri,
            royalty-percentage: royalty-percentage,
            royalty-recipient: royalty-recipient,
            total-supply: u0,
            verified: false,
            created-at: stacks-block-height,
            social-links: social-links
        })
        
        (var-set next-collection-id (+ collection-id u1))
        (unwrap-panic (update-platform-stats "total-collections" u1))
        
        (ok collection-id)))

;; =============================================================================
;; MARKETPLACE FUNCTIONS
;; =============================================================================

;; Create Fixed Price Listing
(define-public (list-nft
    (nft-id uint)
    (price uint)
    (currency (string-ascii 16))
    (expires-at uint)
    (private-sale bool)
    (allowed-buyer (optional principal)))
    (let ((listing-id (var-get next-listing-id))
          (nft-owner (unwrap! (nft-get-owner? crosschain-nft nft-id) ERR_NFT_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender nft-owner) ERR_NOT_AUTHORIZED)
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (> price u0) ERR_INVALID_INPUT)
        (asserts! (> expires-at stacks-block-height) ERR_INVALID_INPUT)
        
        (map-set listings listing-id {
            nft-id: nft-id,
            seller: tx-sender,
            price: price,
            currency: currency,
            expires-at: expires-at,
            active: true,
            created-at: stacks-block-height,
            private-sale: private-sale,
            allowed-buyer: allowed-buyer
        })
        
        (var-set next-listing-id (+ listing-id u1))
        (unwrap-panic (update-platform-stats "active-listings" u1))
        
        (ok listing-id)))

;; Purchase NFT from Fixed Price Listing
(define-public (buy-nft (listing-id uint))
    (let ((listing (unwrap! (map-get? listings listing-id) ERR_LISTING_NOT_FOUND))
          (nft-id (get nft-id listing))
          (seller (get seller listing))
          (price (get price listing))
          (nft-metadata-info (unwrap! (map-get? nft-metadata nft-id) ERR_NFT_NOT_FOUND)))
        
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (get active listing) ERR_LISTING_NOT_FOUND)
        (asserts! (< stacks-block-height (get expires-at listing)) ERR_LISTING_NOT_FOUND)
        (asserts! (not (is-eq tx-sender seller)) ERR_NOT_AUTHORIZED)
        
        ;; Check private sale restrictions
        (if (get private-sale listing)
            (asserts! (is-eq (some tx-sender) (get allowed-buyer listing)) ERR_NOT_AUTHORIZED)
            true)
        
        (let ((marketplace-fee (calculate-marketplace-fee price))
              (royalty-fee (calculate-royalty-fee price (get royalty-percentage nft-metadata-info)))
              (seller-amount (- (- price marketplace-fee) royalty-fee)))
            
            ;; Transfer payment
            (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
            
            ;; Distribute payments
            (try! (as-contract (stx-transfer? seller-amount tx-sender seller)))
            (try! (as-contract (stx-transfer? royalty-fee tx-sender (get royalty-recipient nft-metadata-info))))
            
            ;; Transfer NFT
            (try! (nft-transfer? crosschain-nft nft-id seller tx-sender))
            
            ;; Update listing status
            (map-set listings listing-id (merge listing { active: false }))
            
            ;; Record trade
            (map-set trade-history listing-id {
                nft-id: nft-id,
                seller: seller,
                buyer: tx-sender,
                price: price,
                currency: (get currency listing),
                marketplace-fee: marketplace-fee,
                royalty-fee: royalty-fee,
                trade-type: LISTING_TYPE_FIXED_PRICE,
                timestamp: stacks-block-height,
                block-height: stacks-block-height
            })
            
            ;; Update platform stats
            (var-set total-volume (+ (var-get total-volume) price))
            (var-set marketplace-fee-pool (+ (var-get marketplace-fee-pool) marketplace-fee))
            (unwrap-panic (update-platform-stats "total-sales" u1))
            
            ;; Update user profiles
            (match (map-get? user-profiles seller)
                profile (map-set user-profiles seller
                    (merge profile { total-sales: (+ (get total-sales profile) u1) }))
                true)
            
            (match (map-get? user-profiles tx-sender)
                profile (map-set user-profiles tx-sender
                    (merge profile { total-purchases: (+ (get total-purchases profile) u1) }))
                true)
            
            (ok true))))

;; =============================================================================
;; AUCTION FUNCTIONS
;; =============================================================================

;; Check if auction is active and not expired
(define-private (is-auction-active (auction-id uint))
    (match (map-get? auctions auction-id)
        auction (and 
            (get active auction)
            (not (get finalized auction))
            (>= stacks-block-height (get starts-at auction))
            (< stacks-block-height (get ends-at auction)))
        false))

;; Check if auction has ended
(define-private (is-auction-ended (auction-id uint))
    (match (map-get? auctions auction-id)
        auction (>= stacks-block-height (get ends-at auction))
        false))

;; Create Auction
(define-public (create-auction
    (nft-id uint)
    (auction-type (string-ascii 16))
    (starting-price uint)
    (reserve-price (optional uint))
    (currency (string-ascii 16))
    (duration uint)
    (bid-increment uint))
    (let ((auction-id (var-get next-auction-id))
          (nft-owner (unwrap! (nft-get-owner? crosschain-nft nft-id) ERR_NFT_NOT_FOUND))
          (starts-at stacks-block-height)
          (ends-at (+ stacks-block-height duration)))
        
        (asserts! (is-eq tx-sender nft-owner) ERR_NOT_AUTHORIZED)
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (> starting-price u0) ERR_INVALID_INPUT)
        (asserts! (and (>= duration MIN_AUCTION_DURATION) (<= duration MAX_AUCTION_DURATION)) ERR_INVALID_INPUT)
        (asserts! (> bid-increment u0) ERR_INVALID_INPUT)
        
        (map-set auctions auction-id {
            nft-id: nft-id,
            seller: tx-sender,
            auction-type: auction-type,
            starting-price: starting-price,
            reserve-price: reserve-price,
            current-bid: u0,
            highest-bidder: none,
            currency: currency,
            starts-at: starts-at,
            ends-at: ends-at,
            bid-increment: bid-increment,
            active: true,
            finalized: false
        })
        
        (var-set next-auction-id (+ auction-id u1))
        (unwrap-panic (update-platform-stats "active-auctions" u1))
        
        (ok auction-id)))

;; Place Bid on Auction
(define-public (place-bid (auction-id uint) (bid-amount uint))
    (let ((auction (unwrap! (map-get? auctions auction-id) ERR_AUCTION_NOT_FOUND))
          (nft-id (get nft-id auction))
          (seller (get seller auction))
          (current-bid (get current-bid auction))
          (min-bid (if (is-eq current-bid u0) 
                      (get starting-price auction)
                      (+ current-bid (get bid-increment auction)))))
        
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (is-auction-active auction-id) ERR_AUCTION_ENDED)
        (asserts! (not (is-eq tx-sender seller)) ERR_NOT_AUTHORIZED)
        (asserts! (>= bid-amount min-bid) ERR_BID_TOO_LOW)
        
        ;; Refund previous highest bidder if exists
        (match (get highest-bidder auction)
            prev-bidder (try! (as-contract (stx-transfer? current-bid tx-sender prev-bidder)))
            true)
        
        ;; Transfer new bid amount
        (try! (stx-transfer? bid-amount tx-sender (as-contract tx-sender)))
        
        ;; Record bid
        (map-set auction-bids { auction-id: auction-id, bidder: tx-sender } {
            amount: bid-amount,
            timestamp: stacks-block-height,
            refunded: false
        })
        
        ;; Update auction
        (let ((new-end-time (if (< (- (get ends-at auction) stacks-block-height) AUCTION_EXTENSION)
                               (+ stacks-block-height AUCTION_EXTENSION)
                               (get ends-at auction))))
            (map-set auctions auction-id (merge auction {
                current-bid: bid-amount,
                highest-bidder: (some tx-sender),
                ends-at: new-end-time
            })))
        
        (unwrap-panic (update-platform-stats "total-bids" u1))
        
        (ok true)))

;; Finalize Auction
(define-public (finalize-auction (auction-id uint))
    (let ((auction (unwrap! (map-get? auctions auction-id) ERR_AUCTION_NOT_FOUND))
          (nft-id (get nft-id auction))
          (seller (get seller auction))
          (final-bid (get current-bid auction))
          (winner (get highest-bidder auction))
          (nft-metadata-info (unwrap! (map-get? nft-metadata nft-id) ERR_NFT_NOT_FOUND)))
        
        (asserts! (is-auction-ended auction-id) ERR_AUCTION_NOT_ENDED)
        (asserts! (not (get finalized auction)) ERR_AUCTION_ENDED)
        (asserts! (or (is-eq tx-sender seller) (is-eq (some tx-sender) winner)) ERR_NOT_AUTHORIZED)
        
        ;; Check if reserve price was met (if set)
        (match (get reserve-price auction)
            reserve (asserts! (>= final-bid reserve) ERR_BID_TOO_LOW)
            true)
        
        (match winner
            winning-bidder
            (let ((marketplace-fee (calculate-marketplace-fee final-bid))
                  (royalty-fee (calculate-royalty-fee final-bid (get royalty-percentage nft-metadata-info)))
                  (seller-amount (- (- final-bid marketplace-fee) royalty-fee)))
                
                ;; Distribute payments
                (try! (as-contract (stx-transfer? seller-amount tx-sender seller)))
                (try! (as-contract (stx-transfer? royalty-fee tx-sender (get royalty-recipient nft-metadata-info))))
                
                ;; Transfer NFT to winner
                (try! (nft-transfer? crosschain-nft nft-id seller winning-bidder))
                
                ;; Record trade
                (map-set trade-history auction-id {
                    nft-id: nft-id,
                    seller: seller,
                    buyer: winning-bidder,
                    price: final-bid,
                    currency: (get currency auction),
                    marketplace-fee: marketplace-fee,
                    royalty-fee: royalty-fee,
                    trade-type: LISTING_TYPE_AUCTION,
                    timestamp: stacks-block-height,
                    block-height: stacks-block-height
                })
                
                ;; Update platform stats
                (var-set total-volume (+ (var-get total-volume) final-bid))
                (var-set marketplace-fee-pool (+ (var-get marketplace-fee-pool) marketplace-fee)))
            
            ;; No winner, return NFT to seller (no action needed)
            true)
        
        ;; Mark auction as finalized
        (map-set auctions auction-id (merge auction { active: false, finalized: true }))
        
        (ok true)))

;; =============================================================================
;; CROSS-CHAIN BRIDGE FUNCTIONS
;; =============================================================================

;; Initiate Cross-Chain Transfer
(define-public (initiate-cross-chain-transfer
    (nft-id uint)
    (to-chain uint)
    (recipient (string-ascii 64))
    (required-confirmations uint))
    (let ((transfer-id (var-get next-nft-id))
          (nft-owner (unwrap! (nft-get-owner? crosschain-nft nft-id) ERR_NFT_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender nft-owner) ERR_NOT_AUTHORIZED)
        (asserts! (not (var-get platform-paused)) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-eq to-chain CHAIN_STACKS)) ERR_INVALID_CHAIN)
        
        ;; Lock NFT in contract
        (try! (nft-transfer? crosschain-nft nft-id tx-sender (as-contract tx-sender)))
        
        ;; Record transfer
        (map-set cross-chain-transfers transfer-id {
            nft-id: nft-id,
            from-chain: CHAIN_STACKS,
            to-chain: to-chain,
            sender: tx-sender,
            recipient: recipient,
            status: "pending",
            initiated-at: stacks-block-height,
            completed-at: none,
            validator-confirmations: u0,
            required-confirmations: required-confirmations
        })
        
        (unwrap-panic (update-platform-stats "cross-chain-transfers" u1))
        
        (ok transfer-id)))

;; Bridge Validator Confirmation
(define-public (confirm-cross-chain-transfer (transfer-id uint))
    (let ((transfer (unwrap! (map-get? cross-chain-transfers transfer-id) ERR_NFT_NOT_FOUND))
          (validator (unwrap! (map-get? bridge-validators tx-sender) ERR_BRIDGE_NOT_AUTHORIZED)))
        
        (asserts! (get authorized validator) ERR_BRIDGE_NOT_AUTHORIZED)
        (asserts! (is-eq (get status transfer) "pending") ERR_INVALID_INPUT)
        
        (let ((new-confirmations (+ (get validator-confirmations transfer) u1)))
            (map-set cross-chain-transfers transfer-id (merge transfer {
                validator-confirmations: new-confirmations,
                status: (if (>= new-confirmations (get required-confirmations transfer)) "confirmed" "pending")
            }))
            
            (ok new-confirmations))))

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get NFT Metadata
(define-read-only (get-nft-metadata (nft-id uint))
    (map-get? nft-metadata nft-id))

;; Get NFT Owner
(define-read-only (get-nft-owner (nft-id uint))
    (nft-get-owner? crosschain-nft nft-id))

;; Get Token URI
(define-read-only (get-token-uri (nft-id uint))
    (match (map-get? nft-metadata nft-id)
        metadata (ok (some (get token-uri metadata)))
        (ok none)))

;; Get Listing Details
(define-read-only (get-listing (listing-id uint))
    (map-get? listings listing-id))

;; Get Auction Details
(define-read-only (get-auction (auction-id uint))
    (map-get? auctions auction-id))

;; Get Collection Details
(define-read-only (get-collection (collection-id uint))
    (map-get? collections collection-id))

;; Get User Profile
(define-read-only (get-user-profile (user principal))
    (map-get? user-profiles user))

;; Get Platform Statistics
(define-read-only (get-platform-stats)
    {
        total-volume: (var-get total-volume),
        marketplace-fee-pool: (var-get marketplace-fee-pool),
        total-nfts: (default-to u0 (map-get? platform-stats "total-nfts")),
        total-collections: (default-to u0 (map-get? platform-stats "total-collections")),
        active-listings: (default-to u0 (map-get? platform-stats "active-listings")),
        active-auctions: (default-to u0 (map-get? platform-stats "active-auctions")),
        total-sales: (default-to u0 (map-get? platform-stats "total-sales")),
        total-bids: (default-to u0 (map-get? platform-stats "total-bids")),
        cross-chain-transfers: (default-to u0 (map-get? platform-stats "cross-chain-transfers"))
    })

;; Get Trade History
(define-read-only (get-trade-history (trade-id uint))
    (map-get? trade-history trade-id))

;; Check if auction is active
(define-read-only (get-auction-status (auction-id uint))
    (is-auction-active auction-id))

;; Get Cross-Chain Transfer
(define-read-only (get-cross-chain-transfer (transfer-id uint))
    (map-get? cross-chain-transfers transfer-id))

;; =============================================================================
;; ADMIN FUNCTIONS
;; =============================================================================

;; Authorize Bridge Validator
(define-public (authorize-bridge-validator (validator principal) (stake uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        
        (map-set bridge-validators validator {
            authorized: true,
            stake: stake,
            reputation: u100,
            last-activity: stacks-block-height
        })
        
        (ok true)))

;; Verify Collection
(define-public (verify-collection (collection-id uint))
    (let ((collection (unwrap! (map-get? collections collection-id) ERR_COLLECTION_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        
        (map-set collections collection-id (merge collection { verified: true }))
        
        (ok true)))

;; Emergency Pause
(define-public (toggle-platform-pause)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (var-set platform-paused (not (var-get platform-paused)))
        (ok (var-get platform-paused))))

;; Withdraw Platform Fees
(define-public (withdraw-platform-fees (amount uint) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (<= amount (var-get marketplace-fee-pool)) ERR_INSUFFICIENT_FUNDS)
        
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        (var-set marketplace-fee-pool (- (var-get marketplace-fee-pool) amount))
        
        (ok true)))