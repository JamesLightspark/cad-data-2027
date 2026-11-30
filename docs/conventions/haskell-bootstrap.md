# Haskell bootstrap conventions

Source: the Haskell bootstrapping prompt shared for Lightspark projects (30 Nov 2026), reproduced as given. "stockage" means Stackage (https://www.stackage.org).


This project will be implemented in Haskell using the latest ghc-9.12.x version of the GHC compiler suite.  Moreover we will use the stack build system and define the project in terms of hpack (package.yml) which stack can use intrinsically to build cabal files automatically.   So, we will never touch cabal files directly. 

Stack requires a "resolver" version which is set in its own stack.yaml file.  We will use the latest version available on "stockage" (http://stockage.org) that is marked as a LTS version, or failing that, we will use the latest "Stackage Nightly" version - necessary for later GHC releases that do not yet have an associated LTS resolver version.  

We will use a modern Haskell variant which is decided in GHC by asserting language extensions.  We can do this in the package.yml as a global setting, but we can also set/override language extensions on a per-module basis.  The tradeoffs are generally that fewer active extensions means faster module compilation, yet extensions are necessary to enforce a modern Haskell language surface, which is what we want to do.  We want to assert modernity by using the latest 'Haskell standard' switch in the global extensions (GHC periodically define compound language extension switches that turn on the set of extensions that are considered at the time to be a canonical, quasi-standard set over the absolute base of the language specification.  

Some of the main extensions and language standards we will adopt and use whenever appropriate:
- Modern record syntax.  We will eschew field reference functions (with NoFieldSelectors) and instead, we will turn on the set of extensions that allow record constructors, patterns and dot syntax and we will use these exclusively for all non-trivial data.  
- We will use template Haskell when useful and when this is the most convenient interface to dependencies (e.g. compact EDSLs). 

Styles:
- We will not use positional constructor or pattern syntax for any non-trivial data structures.  These are inflexible under change and syntactically noisy.  We will instead use record syntax.
- We will avoid exceptions as a general error mechanism and instead use Either in the common way to express overt results (Left for errors and Right for success - each with a potential payload).  We will certainly NEVER use "error" as this is akin to a panic.  It could in extremis be used in cases where the code must panic as there is no way to continue.  However, in a long-running server, this should never occur anyway, only perhaps in tools with ephemeral runtimes.
- We will retain module import lists in lexicographical order for the convenience of finding whether a package (and its imported symbols) are present. 
- We will allow ourselves to use compact notations (points free, punning/ellipsis patterns) and any features of Haskell that help with concision.  We should use useful abbreviations like sections for partial application, <$> instead of fmap and other 'operator' forms when applicable.  However, we will always have an eye on readability and understanding and use short comments where necessary to explain expressions.

Libraries:
- Lens, when genuinely useful with complex data structures, or because a library dependency is using them for compact data references/operations
- We will use STM where appropriate for effective concurrency control 
- We will use async where appropriate, it is a very well defined concurrency library and handles many of the tricky details of managing concurrency safely (e.g. in the presence of exceptions)
- We will use Persistent for database interfacing.  If necessary, we will separate data models into 'owned' and 'foreign', with the owned set being fully migrated under persistent, and the foreign never migrated.  
- We will use Yesod for any web stack, which is often useful/required (which integrates well with Persistent and it has a good configuration system too, which we will also use).
- The megaparsec package is an excellent parsing package and has been used successfully for its excellent error handling/messages as well as its speed. 
- Hedgehog is an excellent property-based-testing library

Conventions:
- We will generally follow best practices with Haskell code in terms of formatting, project layout, use of locally scoped  type modules in subdirectories for "components", use of functions from an appropriate abstraction layer (irrespective of library history), e.g. "pure" instead of "return". 
- We will generally, create proposal documents, from which actual implementation plan documents will be created and refined.  Once implementation is in progress we will strictly maintain development ledgers, either in the implementation plan document or a separate document that relates 1:1 with the plan.  All process, outstanding work, deferments and implementation notes will collect in the ledger and be used to direct and fine-tune implementation, potentially through multiple LLM sessions. 
- We will avoid bringing in any other script languages 
- We will create Haskell tools (executables) and endpoints/APIs for all operations command and control, as well as for main logic. 
- We will use PostgreSQL as the preferred database
- We will use Persistent/esqueleto for database queries, except when they transcend the limits of complexity for which that makes sense.   For complex queries, we will have a "database conditioning" module that will be used at startup to verify that PostgreSQL has the stored queries (functions) that we need, and idempotently creates them (with a version in the name) if any are missing.  On the Haskell side we will then call these with the rawSQL function and put any useful wrapper around that to enforce additional types if useful. 
- When seeking external libraries to avoid coding commodity/complex logic, or for bindings, we will first check if there is a high-quality Haskell library that provides the surface we require.   If not we will choose a C or C++ library or other library that can be accessed via Haskell's excellent FFI interface, and we will use that.  This generally achieves the cleanest, most compact solutions with the best performance. 
- We will use stack to fetch/reference dependencies when they are available in a compatible version/form.  However, if a required dependency is only unusable for mundane reasons (lack of minor functionality, hidden states that we absolutely require, incompatible transitive dependencies), then we will vendor the dependent package and make amendments to it in order to make it useable.  We may also do this to fix bugs in the library where that makes sense.  Conversely, we will occasionally review vendored packages against the available official versions in stockage.  If packages that we have previously vendered only for bugs or transitive dependency compatibility become available in their 'fixed' form then we will revert to the standard package(s).  
- If bidirectional, robust web sessions are called for in the design, then websockets on Yesod/WARP are a great solution (with robust session management on top for session negotiation and recovery).  
- Application configuration is best expressed in Yesod's configuration facility, or in TOML or YAML files if we are not using Yesod. 
- State threading with monads and monad transformers is fine in general, however for 'application global' states and widespread configuration and cooperation, it is useful to create a "Globals" module with a singleton/CAF module TVar that keeps a record and permits reads and write to this state via a small set of accessor functions.  This needs to be used very judiciously, but can save a lot of unnecessary context management in appropriate cases. 
- It is valuable to maintain scripts for launching the application in various ways (e.g. goghci.sh to launch in ghci correctly, or goprofiling.sh to launch with profile log generation).  
- We will build with -Werror to force incremental attention to suppressing warnings.  We will also avoid partial functions, including incomplete case analysis.  Total functions and no warnings ensures maximal safety for future refactoring and changes in context. 
- We will ensure good coverage testing with hspec and, where appropriate, hedgehog for property-based-testing.  
- The use of Liquid Haskell is not required BUT its use can be valuable in some projects in order to be very careful about contracts, so it should be considered.  It does increase build times, which is its primary drawback. 
- While Haskell provides an excellent platform for agentic coding, it does have longer build times than some languages.  Implementation plans should always be devised with a good 'topological sort' to avoid reimplementation/rebuilding as much as possible, and tranches (related slices perhaps) should be devised so that decently sized chunks of implementation can be achieved before all the regression tests are run.  Running tests frequently on change sets that are too small is a way to significantly harm project velocity.  

Non-Haskell recommendations:
- While Yesod can provide excellent web server logic, the actual web client logic should be written in typescript with the Vite framework.  This can then be built and served via the Yesod web server.