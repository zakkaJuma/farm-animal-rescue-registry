;; title: farm_animal_rescue_registry
;; version: 1.0.0
;; summary: Smart contract for Farm Animal Rescue Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)

(define-data-var next-animal-id uint u0)
(define-data-var next-rescue-id uint u0)

(define-map animals
  { animal-id: uint }
  {
    species: (string-ascii 30),
    name: (string-ascii 50),
    status: (string-ascii 20),
    owner: principal,
    created-at: uint
  }
)

(define-map rescues
  { rescue-id: uint }
  {
    animal-id: uint,
    rescuer: principal,
    location: (string-ascii 100),
    description: (string-ascii 200),
    resolved: bool,
    created-at: uint
  }
)

(define-map animal-history
  { animal-id: uint }
  {
    total-rescues: uint,
    last-rescue-at: uint
  }
)

(define-public (register-animal (species (string-ascii 30)) (name (string-ascii 50)))
  (let ((animal-id (var-get next-animal-id)))
    (map-set animals
      { animal-id: animal-id }
      {
        species: species,
        name: name,
        status: "healthy",
        owner: tx-sender,
        created-at: burn-block-height
      }
    )
    (var-set next-animal-id (+ animal-id u1))
    (ok animal-id)
  )
)

(define-public (report-rescue (animal-id uint) (location (string-ascii 100)) (description (string-ascii 200)))
  (match (map-get? animals { animal-id: animal-id })
    animal (let ((rescue-id (var-get next-rescue-id)))
      (map-set rescues
        { rescue-id: rescue-id }
        {
          animal-id: animal-id,
          rescuer: tx-sender,
          location: location,
          description: description,
          resolved: false,
          created-at: burn-block-height
        }
      )
      (map-set animal-history
        { animal-id: animal-id }
        {
          total-rescues: (+ (get-total-rescues animal-id) u1),
          last-rescue-at: burn-block-height
        }
      )
      (var-set next-rescue-id (+ rescue-id u1))
      (ok rescue-id)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-animal-status (animal-id uint) (new-status (string-ascii 20)))
  (match (map-get? animals { animal-id: animal-id })
    animal
    (if (is-eq (get owner animal) tx-sender)
      (let ((updated (merge animal { status: new-status })))
        (map-set animals { animal-id: animal-id } updated)
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (resolve-rescue (rescue-id uint))
  (match (map-get? rescues { rescue-id: rescue-id })
    rescue
    (if (is-eq (get rescuer rescue) tx-sender)
      (let ((updated (merge rescue { resolved: true })))
        (map-set rescues { rescue-id: rescue-id } updated)
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-animal (animal-id uint))
  (map-get? animals { animal-id: animal-id })
)

(define-read-only (get-rescue (rescue-id uint))
  (map-get? rescues { rescue-id: rescue-id })
)

(define-read-only (get-total-rescues (animal-id uint))
  (match (map-get? animal-history { animal-id: animal-id })
    history (get total-rescues history)
    u0
  )
)
