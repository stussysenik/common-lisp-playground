# Common Lisp Playground

Learn Common Lisp by building things that actually matter — social media algorithms, game physics, drum machines, restaurant logistics, and grade calculators. Plus classic CS puzzles that'll make you think recursively.

This isn't a textbook. It's a playground. Load a file, paste an expression, change the numbers, see what happens.

## Table of Contents

- [Why Common Lisp?](#why-common-lisp)
- [Setup](#setup)
- [Quick Start](#quick-start)
- [Modules](#modules)
  - [01 — Social Media Virality Engine](#01--social-media-virality-engine)
  - [02 — Projectile Physics for Game Design](#02--projectile-physics-for-game-design)
  - [03 — Beat-Making DSL](#03--beat-making-dsl)
  - [04 — Restaurant Logistics Optimizer](#04--restaurant-logistics-optimizer)
  - [05 — Grade Trajectory Simulator](#05--grade-trajectory-simulator)
  - [Knight's Tour](#knights-tour)
  - [Eight Queens](#eight-queens)
  - [Tower of Hanoi](#tower-of-hanoi)
- [How Each File Works](#how-each-file-works)
- [Career Pathways](#career-pathways)
- [Recommended Reading](#recommended-reading)

## Why Common Lisp?

Most languages make you learn syntax before you can think. Lisp does the opposite — the syntax is so simple (everything is a list) that you spend your time on the actual problem.

**What makes it special:**
- **The REPL** — test any idea instantly. No compile-wait-run cycle.
- **Code is data** — programs are lists. You can write programs that write programs (macros).
- **No boilerplate** — say what you mean, nothing more.
- **60+ years old, still ahead** — features other languages are just now adopting (closures, garbage collection, dynamic typing) were in Lisp in 1958.

Common Lisp is used in AI research, algorithmic trading, game AI, space mission planning (NASA's Deep Space 1), and music composition. It's the language of people who'd rather think hard once than type a lot every day.

## Setup

### Install SBCL (Steel Bank Common Lisp)

**macOS:**
```bash
brew install sbcl
```

**Ubuntu/Debian:**
```bash
sudo apt install sbcl
```

**Arch Linux:**
```bash
sudo pacman -S sbcl
```

**Windows:**
Download the installer from [sbcl.org](http://www.sbcl.org/platform-table.html).

### Verify Installation

```bash
sbcl --version
# Should print something like: SBCL 2.4.x
```

### Clone This Repo

```bash
git clone https://github.com/s3nik/common-lisp-playground.git
cd common-lisp-playground
```

## Quick Start

### Load everything at once:

```bash
sbcl --load playground.lisp
```

This loads all modules and shows a menu of available functions.

### Or load one module at a time:

```bash
sbcl
```

Then in the REPL:
```lisp
(load "src/01-virality.lisp")
```

### Your first expressions:

```lisp
;; How viral is a post with 500 likes, 30 comments, 10 shares, posted 2h ago?
(viral-score 500 30 10 2)

;; Same throw on Earth vs Mars
(compare-planets 20 45)

;; Solve the Knight's Tour on an 8x8 board
(knight-tour-demo 8)

;; See the Tower of Hanoi solve itself
(hanoi-visual 4)
```

## Modules

### 01 — Social Media Virality Engine

**File:** `src/01-virality.lisp`

**Lisp you'll learn:** `defun`, parameters, arithmetic, `let`, `lambda`, `mapcar`, `reduce`, `format`, property lists

**What it does:** Model what makes a post blow up. Weighted engagement scoring, time decay, compound follower growth, ranking posts, finding the best posting time.

```lisp
(load "src/01-virality.lisp")
(analyze-feed *sample-posts*)       ;; Full virality report
(viral-score 500 30 10 2)           ;; Score a single post
(simulate-growth 1000 0.03 30)      ;; 30 days of follower growth
```

---

### 02 — Projectile Physics for Game Design

**File:** `src/02-projectile.lisp`

**Lisp you'll learn:** `sin`/`cos`, `defconstant`, `values` (multiple return values), `multiple-value-bind`, `loop`, `&optional`

**What it does:** Angry Birds-style trajectory modeling. Range, height, flight time. ASCII art trajectories. Same throw on Earth/Mars/Moon/Jupiter.

```lisp
(load "src/02-projectile.lisp")
(compare-planets 20 45)             ;; Same throw, 4 planets
(ascii-trajectory 25 45)            ;; Draw the arc
(optimal-angle)                     ;; Prove 45° is best
```

---

### 03 — Beat-Making DSL

**File:** `src/03-beats.lisp`

**Lisp you'll learn:** `defmacro`, backquote/comma/comma-at, symbols as data, `case`, `&rest` — **this is the macro module**

**What it does:** Turn rhythm notation into executable drum patterns. BPM conversion, swing, TR-808 grid display, Euclidean rhythms (real music algorithm!).

```lisp
(load "src/03-beats.lisp")
(print-grid (beat-pattern 120 kick hihat snare hihat) 4)
(euclidean-rhythm 3 8)              ;; Cuban tresillo
(macroexpand-1 '(beat-pattern 120 kick snare kick kick))  ;; See the macro's output!
```

---

### 04 — Restaurant Logistics Optimizer

**File:** `src/04-restaurant.lisp`

**Lisp you'll learn:** `defstruct`, `reduce`, `remove-if`/`remove-if-not`, `sort` with custom predicates, `&key`, `random`, `push`/`pop`

**What it does:** Model delivery operations. Feasibility checks, kitchen throughput, pizza cooling (Newton's law!), driver assignment, Monte Carlo rush-hour simulation.

```lisp
(load "src/04-restaurant.lisp")
(delivery-feasible-p 50 5 12 30)    ;; Can we handle this?
(print-cooling-curve 95 20)         ;; Watch pizza cool down
(simulate-rush-hour 60 30 3)        ;; Rush hour simulation
```

---

### 05 — Grade Trajectory Simulator

**File:** `src/05-grades.lisp`

**Lisp you'll learn:** `defstruct`, `mapcar`, `apply`, `format` (advanced), `cond`/`case`, `setf`, `copy-structure`, `&rest`

**What it does:** Interactive GPA modeling. What-if scenarios, "what do I need on the final?", study time optimization, semester trend tracking.

```lisp
(load "src/05-grades.lisp")
(print-transcript *my-courses*)              ;; See your grades
(what-if *my-courses* "Algebra II" "A")      ;; What if I aced it?
(final-grade-needed 78.0 0.30 90.0)          ;; What score on the final?
(study-optimizer *my-courses* 20)            ;; Where to focus 20 hours
```

---

### Knight's Tour

**File:** `src/puzzles/knight-tour.lisp`

**Lisp you'll learn:** `make-array`, `aref`, recursion, backtracking, `labels`, `return-from`, `dotimes`

**What it does:** Visit every square on a chessboard with a knight, exactly once. Uses Warnsdorff's heuristic (1823) with backtracking.

```lisp
(load "src/puzzles/knight-tour.lisp")
(knight-tour-demo 8)                ;; Solve and display
(knight-tour-demo 5)                ;; Try smaller boards
```

---

### Eight Queens

**File:** `src/puzzles/eight-queens.lisp`

**Lisp you'll learn:** `cons`/`car`/`cdr`, recursion, `every`/`some`, `remove-if`, accumulator pattern

**What it does:** Place 8 queens on a chessboard so none attack each other. Finds all 92 solutions. Proves it with verification.

```lisp
(load "src/puzzles/eight-queens.lisp")
(print-queens-board (solve-queens-first 8))    ;; One solution
(print-all-solutions 5)                 ;; All solutions for 5x5
(n-queens-stats 4 10)                   ;; Solution counts by board size
```

---

### Tower of Hanoi

**File:** `src/puzzles/tower-of-hanoi.lisp`

**Lisp you'll learn:** Pure recursion, `format`, `labels`, `incf`, `defvar`, `time`, list operations

**What it does:** The canonical recursion puzzle. ASCII art visualization, move counting, exponential growth proof, solution verification.

```lisp
(load "src/puzzles/tower-of-hanoi.lisp")
(hanoi-visual 4)                     ;; Watch it solve itself
(hanoi-stats 1 15)                   ;; Exponential growth table
(verify-hanoi 5)                     ;; Prove the solution is legal
```

## How Each File Works

Every module follows the same structure:

1. **Header** — what Lisp concepts and domain math you'll learn
2. **Building blocks** — small functions with teaching comments
3. **Main model** — the payoff that combines everything
4. **"Try This"** — copy-paste REPL expressions (in comments at the bottom)
5. **"Challenges"** — modifications to try yourself

The comments teach both **why the Lisp construct works** and **why the math works**. You're learning two things at once: a powerful programming language and domain modeling.

## Career Pathways

These napkin-math skills translate to real careers:

| Domain | Role | How Lisp Skills Apply |
|--------|------|----------------------|
| **AI** | AI/ML Engineer | Symbolic reasoning, neuro-symbolic AI, knowledge graphs |
| **Finance** | Quantitative Analyst | Trading algorithm prototyping, risk calculation DSLs |
| **Games** | Gameplay Programmer | Procedural generation, AI scripting, physics prototyping |
| **Robotics** | Automation Engineer | Control systems, sensor DSLs, real-time decision loops |
| **Biotech** | Computational Biologist | DNA pattern matching, protein folding, biological DSLs |
| **DevOps** | Site Reliability Engineer | Config management, deployment automation, internal tooling |
| **Research** | Research Programmer | Data pipelines, domain-specific modeling languages |

## Recommended Reading

- **[Land of Lisp](http://landoflisp.com/)** — Game-building, comic-style intro. Fun and practical.
- **[Common Lisp: A Gentle Introduction](https://www.cs.cmu.edu/~dst/LispBook/)** — Free online. Assumes only arithmetic. Great for beginners.
- **[Practical Common Lisp](https://gigamonkeys.com/book/)** — Free online. Project-based, covers real-world Lisp.
- **[On Lisp](http://www.paulgraham.com/onlisp.html)** — Advanced. Deep dive into macros. Read after the others.
- **[SBCL Manual](http://www.sbcl.org/manual/)** — Reference for the implementation we use.

---

Built as a learning playground. Every file is standalone. Every function is documented. Every module has challenges. Start anywhere. Change anything. Break things. That's how you learn.
