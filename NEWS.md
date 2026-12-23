# shinyasync 0.6.0

## Bug fixes

* `mirai_async()` in an observer gated with `bindEvent()` no longer drops
  the event while an upstream `reactiveAsync()` it reads is catching up. It
  returns a promise that sends the task once the upstream settles, as a
  bound `reactiveAsync()` waits, and a `reactiveValAsync()` holding it
  reports `"running"` meanwhile. A plain `observe()` still halts and re-runs
  when the upstream settles. Telling the two apart reads a shiny internal;
  if that changes, the event is dropped as before.
* Names a `pool_async(everywhere = )` expression binds with `<<-` or with
  `assign()` and a literal name are resident, like names bound with `<-`.
  Before, a session object of the same name was shipped with every task and
  replaced the worker's copy.
* The check a task makes for the names `pool_async(everywhere = )` made
  resident looks only in the worker's global environment, so a resident that
  shares its name with a base or attached function, such as `t` or `filter`,
  is reported as not preloaded instead of passing the check.
* A name the expression only calls is looked up as R looks up a function,
  skipping values of the same name. A session object such as
  `filter <- "wt"` was shipped in place of `dplyr::filter()`, and the package
  was not attached on the worker, so the call failed there.
* A pool started after the last holder released the previous one takes its
  own `everywhere` expression. The first one was kept for the life of the R
  process, so running the app again after editing the preload warned that a
  different expression was already loaded and ran the old one.
* A reader of `status_async()` that had already seen a settled downstream,
  such as a spinner or a `bind_task_button()` button, now sees `"running"`
  when that downstream starts waiting for an upstream async reactive. Only a
  fresh read reported it, so the spinner stayed off and the button returned
  to ready while the upstream ran.
* Functions defined in a box module are shipped to the worker. A box
  module's own environment is not an R namespace, so a helper defined at the
  top of a view module, or one an imported box function calls from its own
  module, was found in the session but neither shipped nor reported as
  missing, and the task failed with "could not find function". Functions a
  top-level `box::use()` attaches are shipped too (#29).
* An S4 generic, such as `DBI::dbConnect()` imported with `box::use()`, is
  shipped as it is instead of being rebound to a copy of its environment,
  which lost its method tables and failed dispatch on the worker.
* `function(e) NULL` keeps its `NULL` body when the expression carries source
  references, as code from a sourced file, a box module or the console does.
  The rewrite deleted the body, so the function returned its srcref instead
  (#30).
* `mirai (>= 2.7.4)` is required. It fixes a race in which a task that
  completed while its promise was being registered never notified, so the
  reactive stayed `"running"` (r-lib/mirai#656, r-lib/nanonext#363). Thanks
  to Charlie Gao (@shikokuchuo) for reviewing and releasing the fix.
  shinyasync's own check after registration is removed. mirai 2.7.4 also
  has `everywhere(.min = )`, which `pool_async(everywhere = )` needs.

## Documentation

* New articles: Get started (`vignette("shinyasync")`), how dependency
  capture works (`vignette("capture")`), deployment and the daemon pool
  (`vignette("deployment")`) and troubleshooting
  (`vignette("troubleshooting")`). The README is shorter and links to them.
* Every exported function has an example, and the reference pages link to
  each other and to the articles.

# shinyasync 0.5.0

## Breaking changes

* `status_async()` returns `"initial"` instead of `"idle"` before the first
  task is sent to a worker, the value `ExtendedTask$status()` returns, so
  status code moves over unchanged. `"idle"` remains the status after
  `cancel_async()` or a worker-side `req()` halt with no value (@hypebright).

## New features

* A function the session cannot resolve warns on the first run, naming the
  function and the fix (attach the package in the session or use
  `pkg::fn()`), instead of failing on the worker after the task has run.
  `print()` lists such functions on a `missing` line (@hypebright).
* `req()`, `validate()`, `invalidateLater()`, `isolate()`, `status_async()`
  and `has_value_async()` are recognised when called through a module
  object, as `shiny$req()` or `shinyasync$status_async()`, which is how
  `box::use(shiny)` binds them in box and rhino apps. Before, such calls ran
  on the worker, and `shiny$isolate()` did not isolate its read.

## Bug fixes

* `bslib::bind_task_button()` returns the async object visibly, as it
  returns an `ExtendedTask` and as `bindEvent()` returns it.
* The message printed when the default pool starts points to the top level of
  `app.R`, where `pool_async()` belongs, not to the server function
  (@hypebright).

# shinyasync 0.4.0

## New features

* `bslib::bind_task_button()` works on `reactiveAsync()`, `observeAsync()`
  and `reactiveValAsync()`: an `input_task_button()` is busy while the task
  runs and ready when it settles or is cancelled (#26).

## Bug fixes

* A resident name used only inside a shipped helper is no longer sent with
  every run; it is checked for on the worker and listed on the `resident`
  line of `print()` (#27).
* A `reactiveValAsync()` created without an assignment, as in `lapply()`,
  gets a label that is unique in the process. An assigned name is kept as
  the label also when the call is piped (#21, #24, @LeonidasZhak).

## Documentation

* `vignette("testing")` covers every primitive and its `wait_for()` matches
  the package's test helper. `vignette("extendedtask")` uses the example
  app's names (#28).

# shinyasync 0.3.0

## New features

* `pool_async()` gains `everywhere`, an expression run once on every worker
  when the pool starts, for data, models and connections every task needs.
  The names it creates are resident: tasks do not ship them and `print()`
  lists them (#15). A connection opened there is closed by a `.Last`
  function assigned in the same expression (#25).
* New `vignette("extendedtask")` writes the example app with `ExtendedTask`
  and with shinyasync side by side.
* The default pool size respects a container's CPU quota or cpuset (#17).

## Bug fixes

* A task settles as soon as its result arrives instead of being polled every
  100 ms. In `shiny::testServer()` a task that finishes within the flush that
  dispatched it now settles in that flush, so a test that expects to see it
  `"running"` should give it some work (#16).
* A `reactiveAsync()` waiting for an upstream async reactive reports
  `"running"` while the upstream runs, and in `mode = "latest"` a run on the
  old upstream value is dropped (#14).
* A `bindEvent()` whose event fires while the upstream async reactive is busy
  or unstarted now runs once the upstream settles; `cancel_async()` drops the
  pending event (#11).
* A name assigned inside an async expression, as in `data <- data()`,
  shadows the session object only after the assignment, so the reactive is
  read rather than shipped or mistaken for a function (#12).
* A task on a named mirai compute profile no longer starts the default pool
  (#20).
* `pool_async()` in `server()` and the first task in that session hold the
  pool once (#18).
* `reactiveValAsync()` is labelled with the name it is assigned to, as
  `shiny::reactiveVal()` is (#21).
* `mirai (>= 2.5.0)` is required; with an older mirai a worker-side `req()`
  became an error (#13).

# shinyasync 0.2.0

## New features

* `pool_async()` is optional: the first task that runs while no daemons are
  set starts a pool with the defaults.
* New `mirai_async()` starts a `mirai` with the same dependency capture as
  `reactiveAsync()`, for feeding a `reactiveValAsync()` (#4).
* New `has_value_async()` tells a first run, which wants a spinner, from a
  refresh, which has a previous value to show (#3).
* `print()` on an async reactive shows what dependency capture resolved
  without running it. In `shiny::devmode()` each task prints on its first
  run; `options(shinyasync.print = FALSE)` turns that off (#5).
* New `vignette("testing")` on testing async reactives with
  `shiny::testServer()` (#7).

## Bug fixes

* A chained async reactive keeps its previous value until its upstream has
  caught up with its inputs, then re-runs, as a chain of `reactive()`
  expressions would (#2).
* A reactive in a module's returned list, read as `mod$wind()`, is hoisted
  like `wind()` instead of shipped.
* `status_async()` and `has_value_async()` inside an async expression are
  evaluated on the session thread.
* `status_async()` starts a `reactiveAsync()` that has not run yet, as
  reading its value does (#1).

# shinyasync 0.1.0

First release.

* `reactiveAsync()`, `observeAsync()` and `reactiveValAsync()`: async
  counterparts of `reactive()`, `observe()` and `reactiveVal()` that evaluate
  on `mirai` daemons, track reactive dependencies, cancel superseded work and
  return the previous value while a new one is computed.
* `status_async()` and `cancel_async()` for spinners and cancel buttons.
* `pool_async()` starts a daemon pool shared by every session in the process.
* `bindEvent()` methods so button-triggered async reactives update outputs.
