
;; title: sports-league
;; version: 1.0.0
;; summary: Amateur Sports League Management System
;; description: Smart contract for managing team registration, schedules, and tournaments in amateur sports leagues

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-TEAM-NOT-FOUND (err u404))
(define-constant ERR-TEAM-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-SEASON (err u400))
(define-constant ERR-GAME-NOT-FOUND (err u404))
(define-constant ERR-TOURNAMENT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-SCORE (err u400))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var current-season uint u1)
(define-data-var next-team-id uint u1)
(define-data-var next-game-id uint u1)
(define-data-var next-tournament-id uint u1)

;; Data maps
(define-map teams
    uint
    {
        name: (string-ascii 50),
        captain: principal,
        players-count: uint,
        season: uint,
        wins: uint,
        losses: uint,
        points: uint,
        active: bool
    }
)

(define-map team-names (string-ascii 50) uint)

(define-map games
    uint
    {
        team1-id: uint,
        team2-id: uint,
        season: uint,
        scheduled-block: uint,
        team1-score: (optional uint),
        team2-score: (optional uint),
        completed: bool,
        tournament-id: (optional uint)
    }
)

(define-map tournaments
    uint
    {
        name: (string-ascii 50),
        season: uint,
        start-block: uint,
        end-block: uint,
        winner-id: (optional uint),
        active: bool
    }
)

;; Public functions

;; Register a new team
(define-public (register-team (team-name (string-ascii 50)) (players-count uint))
    (let 
        (
            (team-id (var-get next-team-id))
            (season (var-get current-season))
        )
        (asserts! (is-none (map-get? team-names team-name)) ERR-TEAM-ALREADY-EXISTS)
        (asserts! (> players-count u0) ERR-INVALID-SEASON)
        
        (map-set teams team-id
            {
                name: team-name,
                captain: tx-sender,
                players-count: players-count,
                season: season,
                wins: u0,
                losses: u0,
                points: u0,
                active: true
            }
        )
        (map-set team-names team-name team-id)
        (var-set next-team-id (+ team-id u1))
        (ok team-id)
    )
)

;; Schedule a game between two teams
(define-public (schedule-game (team1-id uint) (team2-id uint) (scheduled-block uint))
    (let 
        (
            (game-id (var-get next-game-id))
            (season (var-get current-season))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? teams team1-id)) ERR-TEAM-NOT-FOUND)
        (asserts! (is-some (map-get? teams team2-id)) ERR-TEAM-NOT-FOUND)
        (asserts! (not (is-eq team1-id team2-id)) ERR-INVALID-SEASON)
        
        (map-set games game-id
            {
                team1-id: team1-id,
                team2-id: team2-id,
                season: season,
                scheduled-block: scheduled-block,
                team1-score: none,
                team2-score: none,
                completed: false,
                tournament-id: none
            }
        )
        (var-set next-game-id (+ game-id u1))
        (ok game-id)
    )
)

;; Record game result
(define-public (record-game-result (game-id uint) (team1-score uint) (team2-score uint))
    (let 
        (
            (game-data (unwrap! (map-get? games game-id) ERR-GAME-NOT-FOUND))
            (team1-id (get team1-id game-data))
            (team2-id (get team2-id game-data))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get completed game-data)) ERR-INVALID-SCORE)
        
        ;; Update game with scores
        (map-set games game-id (merge game-data
            {
                team1-score: (some team1-score),
                team2-score: (some team2-score),
                completed: true
            }
        ))
        
        ;; Update team records
        (if (> team1-score team2-score)
            (begin
                (update-team-record team1-id true)
                (update-team-record team2-id false)
            )
            (if (> team2-score team1-score)
                (begin
                    (update-team-record team2-id true)
                    (update-team-record team1-id false)
                )
                ;; Tie - no wins/losses recorded
                true
            )
        )
        (ok true)
    )
)

;; Create a tournament
(define-public (create-tournament (tournament-name (string-ascii 50)) (start-block uint) (end-block uint))
    (let 
        (
            (tournament-id (var-get next-tournament-id))
            (season (var-get current-season))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (< start-block end-block) ERR-INVALID-SEASON)
        
        (map-set tournaments tournament-id
            {
                name: tournament-name,
                season: season,
                start-block: start-block,
                end-block: end-block,
                winner-id: none,
                active: true
            }
        )
        (var-set next-tournament-id (+ tournament-id u1))
        (ok tournament-id)
    )
)

;; Set tournament winner
(define-public (set-tournament-winner (tournament-id uint) (winner-team-id uint))
    (let 
        (
            (tournament-data (unwrap! (map-get? tournaments tournament-id) ERR-TOURNAMENT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? teams winner-team-id)) ERR-TEAM-NOT-FOUND)
        
        (map-set tournaments tournament-id (merge tournament-data
            {
                winner-id: (some winner-team-id),
                active: false
            }
        ))
        (ok true)
    )
)

;; Start new season
(define-public (start-new-season)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (var-set current-season (+ (var-get current-season) u1))
        (ok (var-get current-season))
    )
)

;; Read-only functions

;; Get team information
(define-read-only (get-team (team-id uint))
    (map-get? teams team-id)
)

;; Get team by name
(define-read-only (get-team-by-name (team-name (string-ascii 50)))
    (match (map-get? team-names team-name)
        team-id (map-get? teams team-id)
        none
    )
)

;; Get game information
(define-read-only (get-game (game-id uint))
    (map-get? games game-id)
)

;; Get tournament information
(define-read-only (get-tournament (tournament-id uint))
    (map-get? tournaments tournament-id)
)

;; Get current season
(define-read-only (get-current-season)
    (var-get current-season)
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)

;; Private functions

;; Update team win/loss record
(define-private (update-team-record (team-id uint) (won bool))
    (match (map-get? teams team-id)
        team-data
        (begin
            (map-set teams team-id (merge team-data
                {
                    wins: (if won (+ (get wins team-data) u1) (get wins team-data)),
                    losses: (if won (get losses team-data) (+ (get losses team-data) u1)),
                    points: (if won (+ (get points team-data) u3) (get points team-data))
                }
            ))
            true
        )
        false
    )
)
