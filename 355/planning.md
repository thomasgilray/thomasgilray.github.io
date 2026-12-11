---
title: CptS 355 — Planning Notes
subtitle: Washington State University · Fall 2026
description: Planning and retrospective notes for CptS 355, Programming Language Design, at Washington State University, Fall 2026.
keywords: cpts 355, programming language design, wsu, washington state university, interpreters, semantics, python, racket, functional programming, thomas gilray
bg: fewcritters
robots: noindex, nofollow, noarchive
---

These are planning and retrospective notes, one row per class meeting. For the syllabus, readings, grading, and policies, [return to the main page](/355/).

## Schedule

| Date | Plan and notes |
|---|---|
| **Tue, Aug 25**<span class="wk">Week 1</span> | Syntax vs Semantics. Paradigms (listed at board and discussed). Syllabus. {.row-weekstart} |
| **Thu, Aug 27** | Drawing ASTs for simple arithmetic expressions. Warm up with Python 3. REPL. Notebooks. Fibonacci: recursion vs iteration, memoization. Meet your classmates: Levenshtein-distance exercise. |
| **Tue, Sep 1**<span class="wk">Week 2</span> | [Slides](/355/slides/intro-lexing.pdf): Discrete math review. Formal languages; regular languages; interpreting regular expressions. Parsing vs lexing. **Readings:** [*A Whirlwind Tour of Python*](https://jakevdp.github.io/WhirlwindTourOfPython/), Ch. 3–9. [Group assignments posted.](/355/groups.html) {.row-weekstart} |
| **Thu, Sep 3** | Drawing ASTs for regular expressions. Interpretation. Levenshtein-distance warm-up in Python: solving via the `@cache` decorator. Derivatives of languages. |
| **Tue, Sep 8**<span class="wk">Week 3</span> | Derivatives of regular expressions. In class example: lexing with derivatives in Python 3. Functional and object-oriented principles in Python. {.row-weekstart} |
| **Thu, Sep 10** | Lexing with derivatives, continued: built the whole [in-class exercise](/355/code/lexing.py) up in Python 3. Functional and object-oriented principles in Python. Context-free grammars and recursive descent pushed to Sep 17. |
| **Tue, Sep 15**<span class="wk">Week 4</span> | **Exam 1:** Python 3. Syntax trees. Discrete Math. Regular expressions. Lexing and parsing. {.row-weekstart} |
| **Thu, Sep 17** | [Slides](/355/slides/top-down-parsing.pdf): Context-free grammars. Recursive-descent parsing. Clang. Separate Compilation. C/C++. The stack and the heap. Pointers. Memory Management. |
| **Tue, Sep 22**<span class="wk">Week 5</span> | Object-oriented programming in C++. Generics and Templates. The STL. Interpreting Python. {.row-weekstart} |
| **Thu, Sep 24** | Static vs dynamic dispatch. Virtual tables. Interpreters in C++. |
| **Tue, Sep 29**<span class="wk">Week 6</span> | Memory Bugs. RAII. {.row-weekstart} |
| **Thu, Oct 1** | Interpreting Regexes in C++. |
| **Tue, Oct 6**<span class="wk">Week 7</span> | C++. Parsing. Virtual tables. Static vs dynamic dispatch. {.row-weekstart} |
| **Thu, Oct 8** | **Exam 2:** C++, Parsing, Virtual tables, Dispatch, Rust basics.<br>Intro to Rust. |
| **Tue, Oct 13**<span class="wk">Week 8</span> | Intro to Rust, Memory safety. Ownership, Borrowing, Lifetimes. {.row-weekstart} |
| **Thu, Oct 15** | Rust: Polymorphism, Traits. |
| **Tue, Oct 20**<span class="wk">Week 9</span> | Reference counting and shared environments. Interpreters in Rust.<br>**Class is on Zoom Oct 20:** [Zoom link](https://wsu.zoom.us/j/89216556292?pwd=sz8Ebp3zqsCWoUQZvyNKbxCuXQopI0.1) {.row-weekstart} |
| **Thu, Oct 22** | **Extra office hours:** 12–1:30pm, Oct 22, in EME B49.<br>**Coding Exam 1:** C++ or Rust (in person, bring your laptop and 1 page of notes). |
| **Tue, Oct 27**<span class="wk">Week 10</span> | Functional Programming. S-expressions, Intro to Scheme/Racket. {.row-weekstart} |
| **Thu, Oct 29** | **Exam 3:** C/C++, Rust, Structured/OO, Polymorphism, Traits, Memory, RAII, Ownership, Borrowing, Lifetimes, Parsing, Interpreters, S-expressions, Scheme basics. |
| **Tue, Nov 3**<span class="wk">Week 11</span> | Scheme/Racket. Functional programming. {.row-weekstart} |
| **Thu, Nov 5** | Scheme/Racket. Higher-order and first-class functions. |
| **Tue, Nov 10**<span class="wk">Week 12</span> | Interpreters in Scheme. {.row-weekstart} |
| **Thu, Nov 12** | **Coding Exam 2**, on Scheme (in person, bring your laptop and 1 page of notes). |
| **Tue, Nov 17**<span class="wk">Week 13</span> | **Readings:** Section 1 of [our lambda calculus notes](/355/lambda-calculus.pdf).<br>**Guest lecture on Macros via Zoom.** Watch [a recording](https://wsu.zoom.us/rec/share/pc1285DSds9PWrMDRD_3ihQ6cHDQ76T-GMl6rfko6ySsRsMyRV-B5s0JY_O6fkwk.kjf6BOYy8daMb2Wl) here and [see Michael's notes here](https://github.com/michaelballantyne/wsu-pl-fall2026). **Term project proposals due** via PDF upload to Canvas. One per study group or chosen group of 3–6 students. {.row-weekstart} |
| **Thu, Nov 19** | **Exam 4:** Functional Programming, Scheme/Racket, S-expressions, Higher-order and First-class Functions, Recursion. |
| **Tue, Nov 24**<span class="wk">Week 14</span> | *Thanksgiving break, Nov 23–27 — no class, no office hours.* {.row-off .row-weekstart} |
| **Thu, Nov 26** | *Thanksgiving break — no class.* {.row-off} |
| **Tue, Dec 1**<span class="wk">Week 15</span> | **Readings:** Section 2 of [our lambda calculus notes](/355/lambda-calculus.pdf).<br>Lambda Calculus. Interpreters in Scheme. {.row-weekstart} |
| **Thu, Dec 3** | Lambda Calculus. Interpreters in Scheme.<br>**Coding Exam 3.** |
| **Tue, Dec 8**<span class="wk">Week 16</span> | **Readings:** [*Foundations of Databases*](http://webdam.inria.fr/Alice/pdfs/all.pdf), §12.0, §12.1, §12.3, and §13.1.<br>Datalog and logic programming.<br>**Take-home Exam 5 released.** [(slides from today)](/355/slides/sat-datalog.pdf){: .aside } {.row-weekstart} |
| **Thu, Dec 10** | Final project presentations. Each project group should join our [Zoom call](https://wsu.zoom.us/j/89637192255?pwd=x0ns5NFON3lfnSZGHhwCbE1bDfVmi7.1) with 1–2 laptops to record their audio and show any demo. Course wrap-up.<br>**Final project reports due** on Canvas by 11:59pm. |
| **Dec 14–18**<span class="wk">Finals</span> | **Take-home Exam 5 due** on Canvas by 6:30pm, Wednesday, Dec 16. (Submitted via Canvas; see Canvas for the prompt.) {.row-weekstart} |
