# Architecture entropy prompt (the structural half)

`repo-health-audit` scores a project's health from its history and leaves
code structure out. This is the prompt that covers structure. Reid ran it as
a Jetski `/goal` on skills_lint on 2026-12-04; it produced the refactor
stack in google/skills_lint.dart#250 (66 commits, both `lib/` import cycles
removed, one owner per concept, repository checks for the documented
layering, and no change to any flag, exit code or output format), plus an
entropy report, architecture map, decision records and a ranked PR order.

How to use it:

- Start a fresh conversation in the target repo and send the prompt below
  with `/goal`, so the agent keeps going across rounds without asking.
- Replace `<repo>` and `<budget>`. The agent works in an isolated git
  worktree and keeps all code local until you decide what to propose.
- Answer its opening questions, then let it run. Expect a findings doc and a
  PR order first; split the stack into small PRs only once the whole
  direction looks right.
- Run `repo-health-audit` before and after: the scorecard covers bugs,
  releases, tooling, ownership and contracts, which this prompt does not.

```text
Systematically reduce architectural entropy across the entire <repo> codebase, standardize and normalize it, decouple its modules, and manage its complexity, gradually evolving it into a highly structured engineering system that is extremely easy to understand and maintain and well suited to large-scale parallel development by Agents.

Core idea:

Assume today is the product’s first day, but we already know
all the current real requirements, business constraints, and product form.
Consider what this codebase should ideally look like,
then converge toward that state through safe, incremental, verifiable refactoring.

Pursue the following engineering properties:

1. Single Source of Truth
   Every business rule, data definition, configuration, state, and design standard
   should have one clear, authoritative source.

2. Canonical Implementation
   Keep only one standard implementation for the same semantics and responsibility.
   Thoroughly eliminate legacy parallel implementations, duplicated logic, temporary patches,
   meaningless compatibility layers, and multiple coexisting technical solutions.
   Retain compatibility capabilities that have real callers or explicit contract requirements.

3. Deep Modules
   Draw on John Ousterhout’s A Philosophy of Software Design.
   Encapsulate complexity internally and expose capabilities through interfaces that are as simple and stable as possible.
   Reduce shallow modules, meaningless forwarding layers, and abstractions that leak internal implementation.

4. High Cohesion, Low Coupling
   Every module has a clear responsibility, ownership, and dependency direction.
   Modules are highly cohesive internally and interact through stable contracts.
   Eliminate circular dependencies, implicit coupling, cross-layer access, and shared mutable state.

5. Locality of Change
   When changing a business concept, change only one logical location whenever possible.
   Eliminate situations where a single requirement requires synchronized changes across a large number of unrelated files.

6. Deletion over Accumulation
   Prioritize whether unnecessary complexity can be deleted.
   Every time a new standard implementation is introduced, check and migrate existing callers,
   and delete the replaced implementation only after confirming it is safe.
   Do not allow old and new systems to coexist for long periods.

7. Enforceable Architecture
   Turn established engineering standards into machine-enforceable constraints,
   using the type system, linting, AST checks, contract tests, and CI
   to prevent future development from reintroducing eliminated chaos.

Execution process:

First, understand the entire codebase’s real business, architecture, historical decisions,
module relationships, technology stack, existing tests, and production constraints.

Build a complete architecture map, dependency graph, state ownership map,
list of duplicate implementations, list of technical solutions, and list of deviations from standards.

Inspect and remediate them one by one:

UI components and design system
Business logic and domain model
API interfaces and data contracts
State management and data flow
Data access and caching
Configuration and environment variables
Error handling and retry mechanisms
Logging and observability
Permissions and authentication
Naming, directory structure, and module boundaries
Utility functions and shared infrastructure
Testing, build, and development toolchain
Continuously run the following loop:

Scan the entire system
→ Discover architectural entropy and deviations from standards
→ Analyze real callers and dependencies
→ Propose multiple refactoring options
→ Choose the option with the lowest overall complexity
→ Establish a behavioral baseline and tests
→ Complete a full batch of migrations
→ Delete the old implementations that have been replaced
→ Independent review
→ Run verification
→ Establish anti-regression constraints
→ Record the results and continue to the next round

Every refactoring round must form a complete closed loop. Do not only create new abstractions,
new directories, or new interfaces without migrating the original callers.

Apply the Deletion Test to every layer of abstraction:
If this layer is deleted, does the complexity disappear, or does it spread to the callers?
Only abstractions that truly encapsulate complexity are worth keeping.

Acceptance criteria:

Each core business concept has a clear authoritative implementation.
Each core module has a clear responsibility and public interface.
There are no unexplained multiple implementations of the same semantics.
There are no unapproved circular dependencies between core modules.
Business logic is reasonably decoupled from the UI, storage, frameworks, and external services.
New features can be completed within clear module boundaries.
Established critical architectural standards have automated anti-regression checks.
All existing functionality, data compatibility, and external contracts are preserved.
Do not over-abstract, relocate directories with no value, sacrifice readability
to reduce lines of code, or merge concepts with different semantics for the sake of formal uniformity.

Execute in an isolated Git worktree, with each batch of effective improvements committed independently.
Continuously maintain a progress file, architecture decision records, and an optimization task pool.

When encountering items that require product decisions, major architectural changes, or breaking migrations, first try persona review to see if a sub agent with a different persona and context has a better answer, if not,
record them as pending confirmation and continue with other independent tasks.

There is no need to ask whether to continue each round.
Keep executing until all high-value governance tasks have converged,
or the runtime budget (<budget, for example 50% of daily quota>) is reached, or no further improvements can be implemented safely.

Your primary artifact is a doc with the highest value findings followed by a pr order ranked by value and readability. All code stays local to this machine until you are done then we can decide what to put into a pull request.

Finally you have a few minutes to ask me questions before I expect you to work to completion.
```
