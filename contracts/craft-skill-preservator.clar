;; Craft Skill Preservator
;; Preserves traditional crafts through documentation, instructor matching, and workshop coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-workshop-full (err u105))
(define-constant err-not-enrolled (err u106))

;; Data Variables
(define-data-var next-craftsperson-id uint u1)
(define-data-var next-student-id uint u1)
(define-data-var next-workshop-id uint u1)
(define-data-var next-technique-id uint u1)
(define-data-var next-match-id uint u1)

;; Master Craftsperson Profiles
(define-map master-craftspeople
    principal
    {
        craftsperson-id: uint,
        name: (string-ascii 100),
        craft-specialty: (string-ascii 100),
        experience-years: uint,
        bio: (string-ascii 500),
        techniques-mastered: uint,
        students-taught: uint,
        certifications: (list 5 (string-ascii 50)),
        available: bool,
        joined-at: uint
    }
)

;; Student Profiles
(define-map students
    principal
    {
        student-id: uint,
        name: (string-ascii 100),
        interests: (string-ascii 200),
        skill-level: (string-ascii 20),
        workshops-attended: uint,
        techniques-learned: uint,
        current-instructor: (optional principal),
        joined-at: uint
    }
)

;; Craft Techniques Archive
(define-map craft-techniques
    uint
    {
        technique-id: uint,
        name: (string-ascii 100),
        craft-type: (string-ascii 50),
        description: (string-ascii 500),
        difficulty-level: uint,
        documented-by: principal,
        preserved-at: uint,
        cultural-origin: (string-ascii 100)
    }
)

;; Workshops
(define-map workshops
    uint
    {
        workshop-id: uint,
        title: (string-ascii 100),
        craft-type: (string-ascii 50),
        instructor: principal,
        description: (string-ascii 500),
        date: uint,
        duration: uint,
        capacity: uint,
        enrolled: uint,
        technique-id: uint,
        status: (string-ascii 20),
        location: (string-ascii 200)
    }
)

;; Workshop Enrollments
(define-map workshop-enrollments
    {workshop-id: uint, student: principal}
    {
        enrolled-at: uint,
        attended: bool,
        completed: bool,
        skill-rating: (optional uint)
    }
)

;; Student-Instructor Matching
(define-map instructor-matches
    uint
    {
        match-id: uint,
        student: principal,
        instructor: principal,
        craft-type: (string-ascii 50),
        start-date: uint,
        status: (string-ascii 20),
        sessions-completed: uint
    }
)

;; Craft Certifications
(define-map craft-certifications
    {student: principal, technique-id: uint}
    {
        certified-by: principal,
        certified-at: uint,
        proficiency-level: uint,
        notes: (string-ascii 300)
    }
)

;; Cultural Preservation Records
(define-map preservation-records
    {craft-type: (string-ascii 50), preservationist: principal}
    {
        techniques-documented: uint,
        workshops-conducted: uint,
        students-trained: uint,
        last-activity: uint
    }
)

;; Read-only functions

(define-read-only (get-craftsperson (craftsperson principal))
    (map-get? master-craftspeople craftsperson)
)

(define-read-only (get-student (student principal))
    (map-get? students student)
)

(define-read-only (get-technique (technique-id uint))
    (map-get? craft-techniques technique-id)
)

(define-read-only (get-workshop (workshop-id uint))
    (map-get? workshops workshop-id)
)

(define-read-only (get-enrollment (workshop-id uint) (student principal))
    (map-get? workshop-enrollments {workshop-id: workshop-id, student: student})
)

(define-read-only (get-match (match-id uint))
    (map-get? instructor-matches match-id)
)

(define-read-only (get-certification (student principal) (technique-id uint))
    (map-get? craft-certifications {student: student, technique-id: technique-id})
)

;; Public functions

;; Register as master craftsperson
(define-public (register-craftsperson (name (string-ascii 100)) (craft-specialty (string-ascii 100)) (experience-years uint) (bio (string-ascii 500)) (certifications (list 5 (string-ascii 50))))
    (let
        (
            (caller tx-sender)
            (new-id (var-get next-craftsperson-id))
        )
        (asserts! (is-none (map-get? master-craftspeople caller)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-params)
        (map-set master-craftspeople caller {
            craftsperson-id: new-id,
            name: name,
            craft-specialty: craft-specialty,
            experience-years: experience-years,
            bio: bio,
            techniques-mastered: u0,
            students-taught: u0,
            certifications: certifications,
            available: true,
            joined-at: stacks-block-height
        })
        (var-set next-craftsperson-id (+ new-id u1))
        (ok new-id)
    )
)

;; Register as student
(define-public (register-student (name (string-ascii 100)) (interests (string-ascii 200)) (skill-level (string-ascii 20)))
    (let
        (
            (caller tx-sender)
            (new-id (var-get next-student-id))
        )
        (asserts! (is-none (map-get? students caller)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-params)
        (map-set students caller {
            student-id: new-id,
            name: name,
            interests: interests,
            skill-level: skill-level,
            workshops-attended: u0,
            techniques-learned: u0,
            current-instructor: none,
            joined-at: stacks-block-height
        })
        (var-set next-student-id (+ new-id u1))
        (ok new-id)
    )
)

;; Document craft technique
(define-public (document-technique (name (string-ascii 100)) (craft-type (string-ascii 50)) (description (string-ascii 500)) (difficulty-level uint) (cultural-origin (string-ascii 100)))
    (let
        (
            (technique-id (var-get next-technique-id))
            (caller tx-sender)
            (craftsperson-data (unwrap! (map-get? master-craftspeople caller) err-unauthorized))
        )
        (asserts! (> (len name) u0) err-invalid-params)
        (asserts! (<= difficulty-level u5) err-invalid-params)
        
        (map-set craft-techniques technique-id {
            technique-id: technique-id,
            name: name,
            craft-type: craft-type,
            description: description,
            difficulty-level: difficulty-level,
            documented-by: caller,
            preserved-at: stacks-block-height,
            cultural-origin: cultural-origin
        })
        
        (map-set master-craftspeople caller
            (merge craftsperson-data {techniques-mastered: (+ (get techniques-mastered craftsperson-data) u1)})
        )
        
        (var-set next-technique-id (+ technique-id u1))
        (ok technique-id)
    )
)

;; Create workshop
(define-public (create-workshop (title (string-ascii 100)) (craft-type (string-ascii 50)) (description (string-ascii 500)) (date uint) (duration uint) (capacity uint) (technique-id uint) (location (string-ascii 200)))
    (let
        (
            (workshop-id (var-get next-workshop-id))
            (caller tx-sender)
            (craftsperson-data (unwrap! (map-get? master-craftspeople caller) err-unauthorized))
        )
        (asserts! (> (len title) u0) err-invalid-params)
        (asserts! (> capacity u0) err-invalid-params)
        (asserts! (is-some (map-get? craft-techniques technique-id)) err-not-found)
        
        (map-set workshops workshop-id {
            workshop-id: workshop-id,
            title: title,
            craft-type: craft-type,
            instructor: caller,
            description: description,
            date: date,
            duration: duration,
            capacity: capacity,
            enrolled: u0,
            technique-id: technique-id,
            status: "scheduled",
            location: location
        })
        
        (var-set next-workshop-id (+ workshop-id u1))
        (ok workshop-id)
    )
)

;; Enroll in workshop
(define-public (enroll-workshop (workshop-id uint))
    (let
        (
            (workshop-data (unwrap! (map-get? workshops workshop-id) err-not-found))
            (student-data (unwrap! (map-get? students tx-sender) err-not-found))
            (caller tx-sender)
        )
        (asserts! (< (get enrolled workshop-data) (get capacity workshop-data)) err-workshop-full)
        (asserts! (is-none (map-get? workshop-enrollments {workshop-id: workshop-id, student: caller})) err-already-exists)
        
        (map-set workshop-enrollments
            {workshop-id: workshop-id, student: caller}
            {
                enrolled-at: stacks-block-height,
                attended: false,
                completed: false,
                skill-rating: none
            }
        )
        
        (map-set workshops workshop-id
            (merge workshop-data {enrolled: (+ (get enrolled workshop-data) u1)})
        )
        
        (ok true)
    )
)

;; Create instructor match
(define-public (create-match (student principal) (craft-type (string-ascii 50)))
    (let
        (
            (match-id (var-get next-match-id))
            (caller tx-sender)
            (craftsperson-data (unwrap! (map-get? master-craftspeople caller) err-unauthorized))
            (student-data (unwrap! (map-get? students student) err-not-found))
        )
        (asserts! (get available craftsperson-data) err-invalid-params)
        
        (map-set instructor-matches match-id {
            match-id: match-id,
            student: student,
            instructor: caller,
            craft-type: craft-type,
            start-date: stacks-block-height,
            status: "active",
            sessions-completed: u0
        })
        
        (map-set students student
            (merge student-data {current-instructor: (some caller)})
        )
        
        (var-set next-match-id (+ match-id u1))
        (ok match-id)
    )
)

;; Issue certification
(define-public (issue-certification (student principal) (technique-id uint) (proficiency-level uint) (notes (string-ascii 300)))
    (let
        (
            (caller tx-sender)
            (craftsperson-data (unwrap! (map-get? master-craftspeople caller) err-unauthorized))
            (student-data (unwrap! (map-get? students student) err-not-found))
        )
        (asserts! (<= proficiency-level u5) err-invalid-params)
        (asserts! (is-some (map-get? craft-techniques technique-id)) err-not-found)
        
        (map-set craft-certifications
            {student: student, technique-id: technique-id}
            {
                certified-by: caller,
                certified-at: stacks-block-height,
                proficiency-level: proficiency-level,
                notes: notes
            }
        )
        
        (map-set students student
            (merge student-data {techniques-learned: (+ (get techniques-learned student-data) u1)})
        )
        
        (ok true)
    )
)

;; Mark workshop completion
(define-public (complete-workshop (workshop-id uint) (student principal) (skill-rating uint))
    (let
        (
            (workshop-data (unwrap! (map-get? workshops workshop-id) err-not-found))
            (enrollment (unwrap! (map-get? workshop-enrollments {workshop-id: workshop-id, student: student}) err-not-enrolled))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get instructor workshop-data)) err-unauthorized)
        (asserts! (<= skill-rating u5) err-invalid-params)
        
        (map-set workshop-enrollments
            {workshop-id: workshop-id, student: student}
            (merge enrollment {
                attended: true,
                completed: true,
                skill-rating: (some skill-rating)
            })
        )
        (ok true)
    )
)

;; Update craftsperson availability
(define-public (update-availability (available bool))
    (let
        (
            (caller tx-sender)
            (craftsperson-data (unwrap! (map-get? master-craftspeople caller) err-not-found))
        )
        (map-set master-craftspeople caller
            (merge craftsperson-data {available: available})
        )
        (ok true)
    )
)

