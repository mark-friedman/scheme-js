# Continuation Implementation Techniques: Two Papers and a Blog Post

## Overview

These three sources address a fundamental challenge: **how to implement first-class continuations on platforms that don't provide direct stack manipulation**. Two are papers, Pettyjohn et al. (2005) and Marshall (2009), the second building on the first. The third is a 2025 blog post by Marshall, written with an AI's help, that explains the interpreter mechanics behind his 2009 paper, including the rewind protocol the paper doesn't describe. The post is listed second below for its subject, but it came last.

---

## Paper 1: "Continuations from Generalized Stack Inspection" 
*Pettyjohn, Clements, Marshall, Krishnamurthi, Felleisen (ICFP 2005)*

**The Problem**: Managed runtimes like the JVM and CLR don't expose primitives for capturing or restoring the call stack, yet Scheme and other languages require first-class continuations.

**The Solution**: A program transformation that enables stack capture without host language support:

1. **A-Normal Form (ANF) Conversion**: Transform code so every intermediate result is bound to a variable and every call is either an assignment RHS or a return.

2. **Procedure Fragmentation**: Split each function at call boundaries, creating "fragments" that can be re-entered mid-execution.

3. **Continuation Marks**: Introduce `w-c-m` (write-continuation-mark) and `c-c-m` (capture-continuation-mark) primitives that annotate the stack with closures representing suspended computations.

4. **Exception-Based Stack Walking**: When `call/cc` is invoked, throw a special exception. Each stack frame catches it, packages its local state into a closure, appends that to a growing chain, then re-throws.

5. **Defunctionalization**: Convert the closure chain into a data structure (list of frame records) that can be stored and later restored.

**Key Insight**: Keep the **normal call stack for routine execution** — only materialize continuations to the heap when `call/cc` is actually invoked. This avoids the overhead of full CPS transformation.

---

## Blog post: "A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted)"
*Joe Marshall, Abstract Heresies, 28 October 2025* — https://funcall.blogspot.com/2025/10/a-method-for-implementing-first-class.html

**The Context**: A blog post, not a paper. Marshall says at its start that he explained the method to an AI and had it help write the post, and its second half is introduced as an AI-written summary. It describes the practical mechanics of implementing the Pettyjohn technique within an interpreter. The PDF in this directory is an export of the post.

**The Technique: Master Loop with Unwind Events**

1. **Trampoline-Based Interpreter**: The main entry point runs a loop that repeatedly calls `step()` on the current control object.

2. **Unwind Signal**: When a continuation must be captured or restored, the interpreter detects an "unwind event" — a signal that control flow needs to jump non-locally.

3. **Cooperative Protocol**: Each procedure participates in continuation management. When unwinding, each stack frame saves its state before returning.

4. **State Restoration**: When invoking a captured continuation, the interpreter restores the saved frame chain and resumes execution.

**Key Insight**: The interpreter must mediate between the host language's stack (which can't be manipulated directly) and Scheme's continuation semantics (which require arbitrary control flow).

---

## Paper 2: "An Unexceptional Implementation of First-Class Continuations"
*Joe Marshall, International Lisp Conference (ILC 2009), pp. 36–40.* The PDF in this directory is a February 2009 preprint titled "An Unexceptional Implementation of Continuations".

**The Problem**: The Pettyjohn technique works but uses exception throwing to unwind the stack. On the CLR, exception throwing is **~3,800× slower than a normal return** (3,837×, in the preprint's Appendix B).

**The Solution: Replace Exceptions with Sentinel Returns**

1. **Per-Call-Site Trampolines**: Instead of one global trampoline, each call site has its own mini-loop.

2. **Boolean Return Protocol**: Step methods return `true` (continue stepping) or `false` (value ready), using `out`/`ref` parameters for the actual results.

3. **Sentinel Value Detection**: After each call returns, check if the result is a distinguished `UNWIND_STACK` value. If so, capture the current frame and propagate.

4. **Parameter Repurposing**: Cleverly reuse the environment parameter to carry unwinding state, avoiding extra allocations.

**Performance Results**: The C# interpreter matched or exceeded MIT Scheme's C interpreter (`nboyer` 3.928 s against 5.100; `earley` 0.414 s against 0.391). Common Larceny, which keeps continuations on the heap, was 4.7× and 5.7× slower than the C# interpreter on the same two programs. The often-quoted factor of three for heap against stack is Miller and Rozas's earlier measurement, which the paper quotes.

**Key Insight**: The overhead of checking a flag after every return is negligible compared to exception handling overhead. Stack-based continuations dramatically outperform heap-based ones because modern CPUs have specialized hardware for stack operations.

---

## Comprehensive Comparison Table

| Technique/Idea | Paper 1 (Pettyjohn 2005) | Blog post (Marshall 2025) | Paper 2 (Marshall 2009) | This Implementation |
|---------------|---------------------|------------------------------|-----------------------------------|---------------------|
| **Core Approach** | Program transformation + stack inspection | Interpreter with unwind signals | Stack-based + sentinel returns | Explicit frame stack with exception unwind |
| **Stack Representation** | Implicit (host stack) until capture | Implicit until capture | Implicit (host stack) | **Explicit** `FSTACK` array always |
| **Continuation Capture** | Throw exception, catch at each frame | Detect unwind event in loop | Check sentinel after each return | Copy `FSTACK` array |
| **Unwind Mechanism** | Exception throwing | Unwind event propagation | Sentinel value return | `ContinuationUnwind` exception |
| **Performance on Unwind** | Exception per frame (the paper reports no measurements; Marshall later measured a throw at ~3,800× a return on the CLR) | Slow (same mechanism) | Fast (normal return path) | Medium (exceptions only when crossing JS boundary) |
| **Normal Path Overhead** | Handler setup/teardown at calls | Minimal | Flag check after each return | None |
| **Tail Call Support** | Via trampoline or transformation | Via trampoline | Via trampoline + boolean return | Via `step()` returning `true` |
| **A-Normal Form** | Required for transformation | N/A (interpreter-based) | N/A (interpreter-based) | N/A (already using explicit AST nodes) |
| **Procedure Fragmentation** | Required | N/A | N/A | N/A (frames are already data) |
| **Continuation Marks** | `w-c-m` and `c-c-m` primitives | Implicit in frame capture | Implicit in frame capture | Explicit frame objects capture state |
| **Defunctionalization** | Convert closures to data | Already data in interpreter | Already data in interpreter | Frames are already classes/data |
| **Dynamic-Wind Support** | Not addressed | Implied | Not addressed | Full support via `WindFrame` and before/after thunks |
| **Multiple Values** | Not addressed | Not addressed | Not addressed | `Values` class with `call-with-values` |
| **JS Interop Boundary** | N/A | N/A | N/A | `SentinelFrame`/`SentinelResult` + `ContinuationUnwind` |

---

## How This Implementation Synthesizes These Ideas

This `scheme-js` implementation draws from all three papers but is tailored for JavaScript's constraints:

| Paper Concept | This Implementation | Location |
|--------------|---------------------|----------|
| **Explicit continuation frames** (Paper 1's defunctionalized closures) | `AppFrame`, `IfFrame`, `BeginFrame`, etc. | `src/core/interpreter/frames.js` |
| **Lazy heap allocation** (Paper 1's key insight) | Only copy `FSTACK` when `call/cc` invoked | `CallCCNode.step()` in `src/core/interpreter/ast_nodes.js` |
| **Trampoline loop** (Marshall's paper and blog post) | `while (true) step()` | `src/core/interpreter/interpreter.js` |
| **Boolean return protocol** (Marshall 2009) | `step()` returns `true`/`false` | All frame and node `step()` methods |
| **Exception-based unwind** (Paper 1) | `ContinuationUnwind` exception | `src/core/interpreter/values.js` |
| **Master loop catches unwind** (the blog post) | `catch (e) { if ContinuationUnwind... }` | `src/core/interpreter/interpreter.js` |
| **Sentinel for interop boundaries** (inspired by Marshall 2009) | `SentinelFrame` and `SentinelResult` | `src/core/interpreter/interpreter.js` |
| **Common ancestor + unwind/rewind** (not in papers, but standard) | `invokeContinuation()` with `WindFrame` handling | `src/core/interpreter/frames.js` |

---

## Summary

**Pettyjohn et al.** provide the theoretical framework: you can implement continuations without host stack access by transforming programs and using stack inspection. **Marshall's 2009 paper** applies it to an interpreter with per-call-site trampolines and avoids exceptions entirely. **His 2025 blog post** explains the same interpreter's master loop and its rewind protocol.

This implementation is closest to **the blog post's architecture** (interpreter with explicit loop and unwind handling) combined with **the 2009 paper's spirit** (avoid exceptions when possible, use them only when necessary). It improves on Pettyjohn et al. by never needing the ANF/fragmentation transformations — the explicit frame stack achieves the same goal more directly.

The key architectural decision in this implementation is maintaining an **explicit `FSTACK`** rather than relying on JavaScript's implicit call stack. This gives:

- **Simple `call/cc`**: just copy the array
- **Clean dynamic-wind**: frames can be WindFrames with before/after thunks
- **JS interop**: sentinels and exceptions handle boundary crossing
- **No program transformation needed**: the interpreter naturally produces frame data

---

## References

1. Pettyjohn, G., Clements, J., Marshall, J., Krishnamurthi, S., and Felleisen, M. 2005. *Continuations from generalized stack inspection.* ICFP '05. ACM, New York, NY, 216-227.

2. Marshall, J. 2025. *A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted).* Blog post, *Abstract Heresies*, 28 October 2025. https://funcall.blogspot.com/2025/10/a-method-for-implementing-first-class.html

3. Marshall, J. 2009. *An Unexceptional Implementation of First-Class Continuations.* Proceedings of the International Lisp Conference (ILC 2009), pp. 36–40. Association of Lisp Users.
