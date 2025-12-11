;; ToDo App Smart Contract
;; A simple ToDo application built on Stacks blockchain using Clarity

(define-constant ERR-TODO-NOT-FOUND u1)
(define-constant ERR-UNAUTHORIZED u2)
(define-constant ERR-INVALID-INPUT u3)

;; Data structure for a ToDo item
(define-data-var todo-counter uint u0)

;; Map to store todos: (owner, todo-id) -> todo-data
(define-map todos (principal uint) {
    id: uint,
    title: (string-utf8 200),
    description: (optional (string-utf8 1000)),
    completed: bool,
    created-at: uint,
    updated-at: uint
})

;; Map to track user's todo IDs: owner -> (list uint)
(define-map user-todo-ids principal (list 100 uint))

;; Helper function to get the next todo ID
(define-private (next-todo-id)
    (let ((current-id (var-get todo-counter)))
        (var-set todo-counter (+ current-id u1))
        (+ current-id u1)
    )
)

;; Helper function to get user's todo list
(define-private (get-user-todos (owner principal))
    (default-to (list) (map-get? user-todo-ids owner))
)

;; Helper function to add todo ID to user's list
(define-private (add-todo-to-user (owner principal) (todo-id uint))
    (let ((current-list (get-user-todos owner)))
        (map-set user-todo-ids owner (append current-list (list todo-id)))
    )
)

;; Helper function to remove todo ID from user's list
(define-private (remove-todo-from-user (owner principal) (todo-id uint))
    (let ((current-list (get-user-todos owner)))
        (map-set user-todo-ids owner (filter (lambda ((id uint)) (not (is-eq id todo-id))) current-list))
    )
)

;; Create a new todo
(define-public (create-todo (title (string-utf8 200)) (description (optional (string-utf8 1000))))
    (let (
        (caller tx-sender)
        (todo-id (next-todo-id))
        (block-height (block-height))
    )
        (asserts! (> (len title) u0) (err ERR-INVALID-INPUT))
        (map-set todos (tuple (owner caller) (id todo-id)) {
            id: todo-id,
            title: title,
            description: description,
            completed: false,
            created-at: block-height,
            updated-at: block-height
        })
        (add-todo-to-user caller todo-id)
        (ok (tuple (id todo-id) (owner caller)))
    )
)

;; Update a todo's title and/or description
(define-public (update-todo (todo-id uint) (title (string-utf8 200)) (description (optional (string-utf8 1000))))
    (let (
        (caller tx-sender)
        (todo-key (tuple (owner caller) (id todo-id)))
        (todo-data (map-get? todos todo-key))
        (block-height (block-height))
    )
        (asserts! (is-some todo-data) (err ERR-TODO-NOT-FOUND))
        (asserts! (> (len title) u0) (err ERR-INVALID-INPUT))
        (let ((todo (unwrap-panic todo-data)))
            (map-set todos todo-key {
                id: todo-id,
                title: title,
                description: description,
                completed: (get completed todo),
                created-at: (get created-at todo),
                updated-at: block-height
            })
            (ok true)
        )
    )
)

;; Toggle todo completion status
(define-public (toggle-todo (todo-id uint))
    (let (
        (caller tx-sender)
        (todo-key (tuple (owner caller) (id todo-id)))
        (todo-data (map-get? todos todo-key))
        (block-height (block-height))
    )
        (asserts! (is-some todo-data) (err ERR-TODO-NOT-FOUND))
        (let ((todo (unwrap-panic todo-data)))
            (map-set todos todo-key {
                id: todo-id,
                title: (get title todo),
                description: (get description todo),
                completed: (not (get completed todo)),
                created-at: (get created-at todo),
                updated-at: block-height
            })
            (ok true)
        )
    )
)

;; Mark todo as completed
(define-public (complete-todo (todo-id uint))
    (let (
        (caller tx-sender)
        (todo-key (tuple (owner caller) (id todo-id)))
        (todo-data (map-get? todos todo-key))
        (block-height (block-height))
    )
        (asserts! (is-some todo-data) (err ERR-TODO-NOT-FOUND))
        (let ((todo (unwrap-panic todo-data)))
            (map-set todos todo-key {
                id: todo-id,
                title: (get title todo),
                description: (get description todo),
                completed: true,
                created-at: (get created-at todo),
                updated-at: block-height
            })
            (ok true)
        )
    )
)

;; Mark todo as incomplete
(define-public (uncomplete-todo (todo-id uint))
    (let (
        (caller tx-sender)
        (todo-key (tuple (owner caller) (id todo-id)))
        (todo-data (map-get? todos todo-key))
        (block-height (block-height))
    )
        (asserts! (is-some todo-data) (err ERR-TODO-NOT-FOUND))
        (let ((todo (unwrap-panic todo-data)))
            (map-set todos todo-key {
                id: todo-id,
                title: (get title todo),
                description: (get description todo),
                completed: false,
                created-at: (get created-at todo),
                updated-at: block-height
            })
            (ok true)
        )
    )
)

;; Delete a todo
(define-public (delete-todo (todo-id uint))
    (let (
        (caller tx-sender)
        (todo-key (tuple (owner caller) (id todo-id)))
        (todo-data (map-get? todos todo-key))
    )
        (asserts! (is-some todo-data) (err ERR-TODO-NOT-FOUND))
        (map-delete todos todo-key)
        (remove-todo-from-user caller todo-id)
        (ok true)
    )
)

;; Get a specific todo by ID
(define-read-only (get-todo (owner principal) (todo-id uint))
    (map-get? todos (tuple (owner owner) (id todo-id)))
)

;; Get all todo IDs for a user
(define-read-only (get-user-todo-ids (owner principal))
    (get-user-todos owner)
)

;; Get todo count for a user
(define-read-only (get-todo-count (owner principal))
    (len (get-user-todos owner))
)

;; Get completed todo count for a user
(define-read-only (get-completed-count (owner principal))
    (let ((todo-ids (get-user-todos owner)))
        (fold 
            (lambda ((acc uint) (id uint))
                (let ((todo-data (map-get? todos (tuple (owner owner) (id id)))))
                    (if (is-some todo-data)
                        (let ((todo (unwrap-panic todo-data)))
                            (if (get completed todo)
                                (+ acc u1)
                                acc
                            )
                        )
                        acc
                    )
                )
            ) 
            u0 
            todo-ids
        )
    )
)

