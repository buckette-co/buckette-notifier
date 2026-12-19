-- | The first-party Tramaj libraries a Monitors, notifier or forwarder
-- template can import: the @buckette\/*@ namespace.
--
-- A template writes @import("buckette\/open-bucket", {...}).rendered@ and gets
-- one canonical definition of "a button that opens this bucket in the
-- Console", instead of re-typing an action key by hand, where a typo parses,
-- renders and silently does nothing.
--
-- __This module is the single definition__, shared by every host through
-- this package: control-plane re-exports it from
-- its template libraries module (which serves the sources by
-- @GET \/lib\/tramaj@ and evaluates against them in
-- @POST \/utils\/render-template@), the notifier evaluates forwarder
-- templates against the same table, and the Console builds its own table
-- from what @GET \/lib\/tramaj@ serves. No host keeps a second copy, so a
-- preview cannot disagree with what is drawn or sent.
--
-- __Haskell text, not embedded files__: @embedDir@ does not notice a
-- changed file, and a few short programs do not justify
-- inviting that here.
--
-- __Nothing a tenant controls enters the table.__ It is built from this list
-- only, so a tenant can neither define a library nor shadow one.
--
-- __A library's contract is its parameter names, its @vals@ and the action
-- keys it emits__, and saved templates depend on all three for longer than
-- any release. So a change here is additive only: a breaking change is a new
-- library name, never an edit. 'tlParameters' and 'tlActions' state the
-- contract, and the unit suites (control-plane's and this
-- package's) fail when a source stops matching what it declares.
--
-- __A library only names an action; the host decides what it does.__
--
-- __The names say buckette__, the product's name, and
-- there is no @budgetz\/*@ alias: no library resolved under the old name
-- before this module, so no stored template can be using one.
--
-- __The sources carry no comments.__ The Haskell parser accepts @--@
-- comments, but these sources are also parsed by the Console's evaluator;
-- what a library is for is said in 'tlDescription' instead, which both the
-- route and the tests read.
module TramajLibraries.Libraries
  ( TemplateLibrary (..)
  , TemplateLibraryParam (..)
  , templateLibraries
  , templateLibraryNamespace
  , lookupTemplateLibrary
  , templateLibraryTable
  , libraryActionKeys
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Either (partitionEithers)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Text.Megaparsec (errorBundlePretty)

import Tramaj.Analysis (deepActionKeys)
import Tramaj.Eval (LibraryTable)
import Tramaj.Parser (parseProgram)

-- | One parameter a library reads from the object its importer passes.
data TemplateLibraryParam = TemplateLibraryParam
  { tlpName :: Text
  , tlpDescription :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | One importable library, as it is served.
data TemplateLibrary = TemplateLibrary
  { tlName :: Text
  -- ^ What a template passes to @import@.
  , tlDescription :: Text
  -- ^ What it draws or gives.
  , tlParameters :: [TemplateLibraryParam]
  -- ^ Every field it reads from its parameter object. All are required: a
  -- missing one is an evaluation error naming the library.
  , tlActions :: [Text]
  -- ^ Every action key it can emit, sorted. A host that dispatches actions
  -- needs an arm for each.
  , tlSource :: Text
  -- ^ The Tramaj program.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | The prefix every library here is named under.
templateLibraryNamespace :: Text
templateLibraryNamespace = "buckette/"

-- | Every library, in the order the index lists them. A new one goes at the
-- end.
templateLibraries :: [TemplateLibrary]
templateLibraries =
  [ TemplateLibrary
      { tlName = "buckette/logo"
      , tlDescription =
          "The buckette wordmark, as text in the Console's brand face. Use: import(\"buckette/logo\", {}).rendered"
      , tlParameters = []
      , tlActions = []
      , tlSource = ".span(class: \"brand-mark\", \"buckette\")"
      }
  , TemplateLibrary
      { tlName = "buckette/open-bucket"
      , tlDescription =
          "A button that opens a bucket in the Console. Use: import(\"buckette/open-bucket\", {\"bucket\": $b.bucketId, \"label\": \"Open\"}).rendered. "
            <> "In a list, bind it once and give the parameters per item: @open=import(\"buckette/open-bucket\", {}) then $open({\"bucket\": $b.bucketId, \"label\": $b.bucketTitle}).rendered"
      , tlParameters =
          [ TemplateLibraryParam "bucket" "The bucket's id, a string."
          , TemplateLibraryParam "label" "The button's text."
          ]
      , tlActions = ["buckette:open-bucket"]
      , tlSource =
          ".button(action(\"on-click\", \"buckette:open-bucket\", {\"bucket\": $ctx.bucket}), $ctx.label)"
      }
  , consoleLibrary
  , consumptionBarsLibrary
  , statusDotLibrary
  , replenishBucketLibrary
  , freezeBucketLibrary
  , gardenLibrary
  , projectzSlotsLibrary
  , projectzUsageLibrary
  , projectzBurndownLibrary
  ]

-- * @buckette\/projectz\/*@
--
-- Three drawings for the buckets an integration such as projectz creates
-- or binds in a tenant, by a metadata convention their predicates and
-- parameters rely on. They are what the monitors projectz proposes are made of, and any
-- Template widget can import them.
--
-- Each reads a Template widget's own bucket list and draws with
-- @buckette\/consumption-bars@' classes (@tl-bars@, @tl-bar-track@,
-- @tl-bar-fill@), so the Console needs no stylesheet change for them.
-- Amounts go through @real@, as every context number must (an amount is an
-- integer at 40 and a float at 12.5).

-- | The one number format the three share: no decimals for a whole
-- amount, two otherwise, thousands separated.
projectzAmount :: Text
projectzAmount = "@amount = (x) => format-number($x, branch(2, eq(real(floor($x)), $x), 0), \",\")"

-- | @buckette\/projectz\/slots-per-feature@: how a resource is split. Per
-- bucket holding the dimension, its size (the capacity, or the balance
-- where there is none) as a share of what the buckets hold together,
-- largest first. A size below zero counts for nothing.
projectzSlotsLibrary :: TemplateLibrary
projectzSlotsLibrary =
  TemplateLibrary
    { tlName = "buckette/projectz/slots-per-feature"
    , tlDescription =
        "How a resource is split across buckets: a bar per bucket for its share of the capacity the buckets hold together, largest first. "
          <> "Use in a Template widget whose clauses select the buckets (for projectz, metadata projectz/kind = feature): "
          <> "import(\"buckette/projectz/slots-per-feature\", {\"buckets\": $ctx.buckets, \"dimension\": \"seconds\"}).rendered. "
          <> "A bucket without the dimension is left out; one without a capacity counts for its balance."
    , tlParameters =
        [ TemplateLibraryParam "buckets" "The buckets to draw, as a Template widget's $ctx.buckets gives them (bucketTitle or bucketId, and bucketResources)."
        , TemplateLibraryParam "dimension" "The dimension that is split, a string such as \"slots\"."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@dim = $ctx.dimension"
          , projectzAmount
          , "@size-of = (ra) => branch(real($ra.raCurrent), not(eq(lookup($ra, \"raMaximum\", null), null)), real(lookup($ra, \"raMaximum\", 0)))"
          , "@rows = sort-by-descending(map(filter($ctx.buckets, (b) => has($b.bucketResources, $dim)), (b) => {"
          , "  \"name\": lookup($b, \"bucketTitle\", $b.bucketId),"
          , "  \"size\": branch($size-of(lookup($b.bucketResources, $dim, {})), lt($size-of(lookup($b.bucketResources, $dim, {})), 0.0), 0.0)"
          , "}), (r) => $r.size)"
          , "@total = fold($rows, 0.0, (acc, r) => sum($acc, $r.size))"
          , "@share = (r) => branch(product(100.0, quotient($r.size, $total)), lte($total, 0.0), 0.0)"
          , "@row = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track\", title: \"`$amount($r.size)` of `$amount($total)`\","
          , "    .span(class: \"tl-bar-fill tl-bar-low\", style: \"width: `format-number($share($r), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", \"`$amount($r.size)` of `$amount($total)` (`format-number($share($r), 0, \",\")` %)\"))"
          , ".div(class: \"tl-bars\","
          , "  branch(map($rows, (r) => $row($r)), eq(cardinality($rows), 0),"
          , "    .p(class: \"tl-bars-empty\", \"No bucket here has the dimension `$dim`.\")))"
          ]
    }

-- | @buckette\/projectz\/usage-by-class@: what was used, per value of one
-- metadata key. Used is what has left the dimension: with a capacity,
-- @raMaximum - raCurrent@; without one, the balance below zero (a
-- Reporting dimension that starts at 0); never below zero. A bucket
-- without the key is counted under @unclassified@. A bar is a class's
-- share of everything used, largest first.
projectzUsageLibrary :: TemplateLibrary
projectzUsageLibrary =
  TemplateLibrary
    { tlName = "buckette/projectz/usage-by-class"
    , tlDescription =
        "What was used of one dimension, per value of a bucket metadata key: a bar per value for its share of everything used, largest first, with how many buckets it covers. "
          <> "Use in a Template widget: import(\"buckette/projectz/usage-by-class\", {\"buckets\": $ctx.buckets, \"dimension\": \"seconds\", \"class\": \"projectz/class\"}).rendered. "
          <> "Used is the capacity minus what is left (what went below zero where there is no capacity). A bucket without the key is counted under \"unclassified\"; one without the dimension is left out."
    , tlParameters =
        [ TemplateLibraryParam "buckets" "The buckets to count, as a Template widget's $ctx.buckets gives them (bucketMetadata and bucketResources)."
        , TemplateLibraryParam "dimension" "The dimension whose use is counted, a string such as \"seconds\"."
        , TemplateLibraryParam "class" "The metadata key whose value is the bucket's class, a string such as \"projectz/class\"."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@dim = $ctx.dimension"
          , "@class-key = $ctx.class"
          , projectzAmount
          , "@used-of = (ra) => branch(negate(real($ra.raCurrent)), not(eq(lookup($ra, \"raMaximum\", null), null)), sum(real(lookup($ra, \"raMaximum\", 0)), negate(real($ra.raCurrent))))"
          , "@rows = map(filter($ctx.buckets, (b) => has($b.bucketResources, $dim)), (b) => {"
          , "  \"class\": str(lookup($b.bucketMetadata, $class-key, \"unclassified\")),"
          , "  \"used\": branch($used-of(lookup($b.bucketResources, $dim, {})), lt($used-of(lookup($b.bucketResources, $dim, {})), 0.0), 0.0)"
          , "})"
          , "@names = fold(map($rows, (r) => $r.class), [], (acc, c) => branch(append($acc, $c), gt(cardinality(filter($acc, (x) => eq($x, $c))), 0), $acc))"
          , "@groups = sort-by-descending(map(sort-by($names, (c) => $c), (c) => {"
          , "  \"name\": $c,"
          , "  \"count\": cardinality(filter($rows, (r) => eq($r.class, $c))),"
          , "  \"used\": fold(filter($rows, (r) => eq($r.class, $c)), 0.0, (acc, r) => sum($acc, $r.used))"
          , "}), (g) => $g.used)"
          , "@total = fold($groups, 0.0, (acc, g) => sum($acc, $g.used))"
          , "@share = (g) => branch(product(100.0, quotient($g.used, $total)), lte($total, 0.0), 0.0)"
          , "@buckets-text = (n) => branch(\"`$n` buckets\", eq($n, 1), \"1 bucket\")"
          , "@row = (g) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $g.name),"
          , "  .span(class: \"tl-bar-track\", title: \"`$amount($g.used)` used of `$amount($total)` in all\","
          , "    .span(class: \"tl-bar-fill tl-bar-low\", style: \"width: `format-number($share($g), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", \"`$amount($g.used)` used (`format-number($share($g), 0, \",\")` %), `$buckets-text($g.count)`\"))"
          , ".div(class: \"tl-bars\","
          , "  branch(map($groups, (g) => $row($g)), eq(cardinality($rows), 0),"
          , "    .p(class: \"tl-bars-empty\", \"No bucket here has the dimension `$dim`.\")))"
          ]
    }

-- | @buckette\/projectz\/burndown@: what is left beside what the plan says
-- should be left, read now. For a bucket with a capacity: left is
-- @raCurrent \/ raMaximum@, and the plan's figure is one minus
-- @bucketAgeDays@ over the planned days (the metadata value under the key
-- given, a number), both kept within 0 and 100 %. Ten points under the
-- plan's figure is "over plan" (spending faster than planned, the red
-- bar), ten above is "under plan" (the amber one). A bucket without
-- planned days draws what is left and says "no plan"; one without a
-- capacity has nothing to burn down and is left out.
--
-- It is one reading, not a curve: a burndown over time is a Series widget
-- on the same clauses.
projectzBurndownLibrary :: TemplateLibrary
projectzBurndownLibrary =
  TemplateLibrary
    { tlName = "buckette/projectz/burndown"
    , tlDescription =
        "What is left of each bucket's capacity beside what its plan says should be left today: a bar per bucket, and whether it is on plan, over plan (spending faster) or under plan. "
          <> "Use in a Template widget: import(\"buckette/projectz/burndown\", {\"buckets\": $ctx.buckets, \"dimension\": \"seconds\", \"planned\": \"projectz/planned-days\"}).rendered. "
          <> "The plan's figure is the bucket's age (bucketAgeDays) over the planned days, the metadata value under the key given, a number; a bucket without it says \"no plan\". "
          <> "A bucket without a capacity for the dimension is left out. For the curve over time, put a Series widget beside it."
    , tlParameters =
        [ TemplateLibraryParam "buckets" "The buckets to draw, as a Template widget's $ctx.buckets gives them (bucketTitle or bucketId, bucketMetadata, bucketResources, bucketAgeDays)."
        , TemplateLibraryParam "dimension" "The dimension that burns down, a string such as \"seconds\"."
        , TemplateLibraryParam "planned" "The metadata key holding the planned number of days, a string such as \"projectz/planned-days\"."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@dim = $ctx.dimension"
          , "@planned-key = $ctx.planned"
          , projectzAmount
          , "@capped = (b) => not(eq(lookup(lookup($b.bucketResources, $dim, {}), \"raMaximum\", null), null))"
          , "@rows = map(filter($ctx.buckets, (b) => $capped($b)), (b) => {"
          , "  \"name\": lookup($b, \"bucketTitle\", $b.bucketId),"
          , "  \"left\": real(lookup($b.bucketResources, $dim, {}).raCurrent),"
          , "  \"cap\": real(lookup($b.bucketResources, $dim, {}).raMaximum),"
          , "  \"age\": real($b.bucketAgeDays),"
          , "  \"planned\": lookup($b.bucketMetadata, $planned-key, null)"
          , "})"
          , "@clamp = (x) => branch($x, lt($x, 0.0), 0.0, gt($x, 100.0), 100.0)"
          , "@pct = (x) => format-number($x, 0, \",\")"
          , "@left-pct = (r) => branch($clamp(product(100.0, quotient($r.left, $r.cap))), lte($r.cap, 0.0), 0.0)"
          , "@has-plan = (r) => branch(gt(real($r.planned), 0.0), eq($r.planned, null), false)"
          , "@plan-pct = (r) => $clamp(product(100.0, sum(1.0, negate(quotient($r.age, real($r.planned))))))"
          , "@gap = (r) => sum($left-pct($r), negate($plan-pct($r)))"
          , "@verdict = (r) => branch(\"on plan\", lt($gap($r), -10.0), \"over plan\", gt($gap($r), 10.0), \"under plan\")"
          , "@level = (r) => branch(\"tl-bar-low\", lt($gap($r), -10.0), \"tl-bar-high\", gt($gap($r), 10.0), \"tl-bar-mid\")"
          , "@with-plan = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track\", title: \"`$amount($r.left)` left of `$amount($r.cap)`; the plan says `$pct($plan-pct($r))` % left on day `$pct($r.age)` of `$pct(real($r.planned))`\","
          , "    .span(class: \"tl-bar-fill \" <> $level($r), style: \"width: `format-number($left-pct($r), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", \"`$pct($left-pct($r))` % left, plan `$pct($plan-pct($r))` %: `$verdict($r)`\"))"
          , "@without-plan = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track\", title: \"`$amount($r.left)` left of `$amount($r.cap)`\","
          , "    .span(class: \"tl-bar-fill tl-bar-low\", style: \"width: `format-number($left-pct($r), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", \"`$pct($left-pct($r))` % left, no plan\"))"
          , ".div(class: \"tl-bars\","
          , "  branch(map($rows, (r) => branch($without-plan($r), $has-plan($r), $with-plan($r))), eq(cardinality($rows), 0),"
          , "    .p(class: \"tl-bars-empty\", \"No bucket here has a capacity for the dimension `$dim`.\")))"
          ]
    }

-- | @buckette\/consumption-bars@: a horizontal bar per bucket, how much of
-- one dimension's capacity has been used.
--
-- It takes a Template widget's own bucket list and reads, for each bucket
-- holding the dimension, @raCurrent@ (what is left) and @raMaximum@ (the
-- capacity). Used is capacity minus left, through 'real' on both, since an
-- amount is an integer at 40 and a float at 12.5 (a whole JSON number
-- becomes an integer, any other a float). A bucket without a capacity has no share to draw, and says
-- "no limit" instead of drawing an empty or full bar. A balance above the
-- capacity draws an empty bar and one below zero (a metered overage) a full
-- one, so a bar never leaves its track; the text says the real figures,
-- a share above 100 % included.
--
-- __A split is an allocation, not consumption__. A parent that funded sub-buckets has a balance well below
-- its capacity without having used any of it, and drawing capacity minus
-- balance painted it nearly spent beside children at 20 %. So what a
-- bucket moved to sub-buckets is taken off first: the sum of the
-- capacities of its direct sub-buckets (@bucketParentId@) in the same
-- list that hold the dimension with a capacity, since a split caps the
-- child at its allocation unless asked otherwise (@CapAtAllocation@), and
-- never more than the gap between capacity and balance (a parent refilled
-- since, or a child that got more than it was split, would otherwise make
-- the use negative). The bar is then the use against what the bucket
-- kept, and a note under it (@tl-bars-note@, a line of its own across
-- the bar and figure columns) says the moved part in words. It is an estimate from
-- the list alone: a sub-bucket the widget does not match is not counted,
-- a reclaim is not seen, and a child split with @InheritParentMax@ counts
-- at its inherited ceiling (the clamp bounds that). Pacing, which reads
-- the history, gives the exact figure.
--
-- The buckets and their resources are read by path, so a list that is not
-- a Template widget's (no @bucketResources@) is an error naming this
-- library rather than an empty chart.
consumptionBarsLibrary :: TemplateLibrary
consumptionBarsLibrary =
  TemplateLibrary
    { tlName = "buckette/consumption-bars"
    , tlDescription =
        "A bar per bucket: how much of one dimension's capacity has been used. "
          <> "Use in a Template widget: import(\"buckette/consumption-bars\", {\"buckets\": $ctx.buckets, \"dimension\": \"tokens\"}).rendered. "
          <> "A bucket without the dimension is left out; one without a capacity says \"no limit\" instead of a bar. "
          <> "What a bucket moved to its sub-buckets in the same list (the sum of their capacities) is an allocation, not use: its bar is drawn against what it kept, and the moved part is said in words. "
          <> "A bar is coloured by the share used: under 75 %, from 75 %, from 90 %."
    , tlParameters =
        [ TemplateLibraryParam "buckets" "The buckets to draw, as a Template widget's $ctx.buckets gives them (bucketTitle or bucketId, and bucketResources)."
        , TemplateLibraryParam "dimension" "The dimension to draw, a string such as \"tokens\"."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@dim = $ctx.dimension"
          , "@amount = (x) => format-number($x, branch(2, eq(real(floor($x)), $x), 0), \",\")"
          , "@cap-of = (b) => lookup(lookup($b.bucketResources, $dim, {}), \"raMaximum\", null)"
          , "@held = filter($ctx.buckets, (b) => has($b.bucketResources, $dim))"
          , "@children-of = (id) => filter($held, (c) => and(eq(lookup($c, \"bucketParentId\", null), $id), not(eq($cap-of($c), null))))"
          , "@rows = map($held, (b) => {"
          , "  \"name\": lookup($b, \"bucketTitle\", $b.bucketId),"
          , "  \"left\": real(lookup($b.bucketResources, $dim, {}).raCurrent),"
          , "  \"cap\": $cap-of($b),"
          , "  \"split\": fold($children-of($b.bucketId), 0.0, (acc, c) => sum($acc, real($cap-of($c)))),"
          , "  \"subs\": cardinality($children-of($b.bucketId))"
          , "})"
          , "@gap = (r) => sum(real($r.cap), negate($r.left))"
          , "@moved = (r) => branch($r.split, lt($gap($r), 0.0), 0.0, gt($r.split, $gap($r)), $gap($r))"
          , "@kept = (r) => sum(real($r.cap), negate($moved($r)))"
          , "@used = (r) => sum($gap($r), negate($moved($r)))"
          , "@ratio = (r) => quotient($used($r), $kept($r))"
          , "@share = (r) => branch(product(100.0, $ratio($r)), lte($kept($r), 0.0), branch(100.0, gt($moved($r), 0.0), 0.0), gt($ratio($r), 1.0), 100.0, lt($ratio($r), 0.0), 0.0)"
          , "@percent = (r) => branch(format-number(product(100.0, $ratio($r)), 0, \",\") <> \" %\", lte($kept($r), 0.0), \"no capacity\")"
          , "@level = (pct) => branch(\"tl-bar-low\", gte($pct, 90.0), \"tl-bar-high\", gte($pct, 75.0), \"tl-bar-mid\")"
          , "@sub-word = (r) => branch(\"`$r.subs` sub-buckets\", eq($r.subs, 1), \"its sub-bucket\")"
          , "@moved-words = (r) => branch(\"`$amount($moved($r))` moved to `$sub-word($r)`\", eq($moved($r), real($r.cap)), \"all `$amount(real($r.cap))` moved to `$sub-word($r)`\")"
          , "@limited = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track\", title: \"`$amount($used($r))` used of `$amount($kept($r))`\","
          , "    .span(class: \"tl-bar-fill \" <> $level($share($r)), style: \"width: `format-number($share($r), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", \"`$amount($used($r))` of `$amount($kept($r))` (`$percent($r)`)\"))"
          , "@parent = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track\", title: branch(\"`$amount($used($r))` used of the `$amount($kept($r))` it kept; `$amount($moved($r))` of `$amount(real($r.cap))` was moved to `$sub-word($r)`, an allocation, not consumption\", lte($kept($r), 0.0), \"All `$amount(real($r.cap))` was moved to `$sub-word($r)`, an allocation, not consumption\"),"
          , "    .span(class: \"tl-bar-fill \" <> $level($share($r)), style: \"width: `format-number($share($r), 1, \"\")`%\")),"
          , "  .span(class: \"tl-bars-figure\", branch(\"`$amount($used($r))` of `$amount($kept($r))` kept (`$percent($r)`)\", lte($kept($r), 0.0), \"nothing kept\")),"
          , "  .span(class: \"tl-bars-note\", \"`$moved-words($r)`: an allocation, not use\"))"
          , "@unlimited = (r) => .div(class: \"tl-bars-row\","
          , "  .span(class: \"tl-bars-name\", $r.name),"
          , "  .span(class: \"tl-bar-track tl-bar-track-none\"),"
          , "  .span(class: \"tl-bars-figure\", \"no limit, `$amount($r.left)` left\"))"
          , ".div(class: \"tl-bars\","
          , "  branch(map($rows, (r) => branch(branch($limited($r), gt($moved($r), 0.0), $parent($r)), eq($r.cap, null), $unlimited($r))), eq(cardinality($rows), 0),"
          , "    .p(class: \"tl-bars-empty\", \"No bucket here has the dimension `$dim`.\")))"
          ]
    }

-- | @buckette\/status-dot@: a traffic-light dot with a label. The colour is
-- one of four words; any other value draws a hollow dot whose tooltip names
-- the value it was given and the four it takes, so a typo shows on the
-- page instead of drawing a plausible colour.
statusDotLibrary :: TemplateLibrary
statusDotLibrary =
  TemplateLibrary
    { tlName = "buckette/status-dot"
    , tlDescription =
        "A coloured dot and a label, for a traffic-light status. "
          <> "Use: import(\"buckette/status-dot\", {\"status\": \"green\", \"label\": \"All good\"}).rendered. "
          <> "status is green, amber, red or grey; any other value draws a hollow dot that says so. "
          <> "From a bucket: {\"status\": branch(\"green\", eq($b.bucketStatus, \"Depleted\"), \"red\", eq($b.bucketStatus, \"Frozen\"), \"grey\"), \"label\": $b.bucketTitle}"
    , tlParameters =
        [ TemplateLibraryParam "status" "green, amber, red or grey."
        , TemplateLibraryParam "label" "The text beside the dot."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@s = $ctx.status"
          , "@known = or(eq($s, \"green\"), eq($s, \"amber\"), eq($s, \"red\"), eq($s, \"grey\"))"
          , ".span(class: branch(\"tl-dot tl-dot-unknown\", $known, \"tl-dot tl-dot-\" <> $s),"
          , "  title: branch(\"Unknown status `$s`: use green, amber, red or grey\", $known, $s),"
          , "  .span(class: \"tl-dot-mark\", \"aria-hidden\": \"true\"),"
          , "  .span(class: \"tl-dot-label\", $ctx.label))"
          ]
    }

-- | @buckette\/replenish-bucket@: a button that opens the Console's
-- Replenish panel for a bucket with the dimension chosen. It never refills
-- on its own: the person types the amount and presses Replenish there,
-- under the connected key's own scopes, like the bucket menu's entry.
replenishBucketLibrary :: TemplateLibrary
replenishBucketLibrary =
  TemplateLibrary
    { tlName = "buckette/replenish-bucket"
    , tlDescription =
        "A button that opens the Console's Replenish panel for a bucket, with the dimension chosen; the amount is typed and confirmed there. "
          <> "Use: import(\"buckette/replenish-bucket\", {\"bucket\": $b.bucketId, \"dimension\": \"tokens\", \"label\": \"Replenish\"}).rendered. "
          <> "Works in a Template widget where its bucket actions are on (the connected tenant's monitors)."
    , tlParameters =
        [ TemplateLibraryParam "bucket" "The bucket's id, a string."
        , TemplateLibraryParam "dimension" "The dimension to refill, a string."
        , TemplateLibraryParam "label" "The button's text."
        ]
    , tlActions = ["buckette:replenish-bucket"]
    , tlSource =
        ".button(action(\"on-click\", \"buckette:replenish-bucket\", {\"bucket\": $ctx.bucket, \"dimension\": $ctx.dimension}), $ctx.label)"
    }

-- | @buckette\/freeze-bucket@: a button that opens the Console's Emergency
-- panel for a bucket, where Freeze is. It never freezes on its own: the
-- person presses Freeze there, which needs the admin scope.
freezeBucketLibrary :: TemplateLibrary
freezeBucketLibrary =
  TemplateLibrary
    { tlName = "buckette/freeze-bucket"
    , tlDescription =
        "A button that opens the Console's Emergency panel for a bucket, where it can be frozen (and drained); the freeze is confirmed there. "
          <> "Use: import(\"buckette/freeze-bucket\", {\"bucket\": $b.bucketId, \"label\": \"Freeze\"}).rendered. "
          <> "Works in a Template widget where its bucket actions are on (the connected tenant's monitors)."
    , tlParameters =
        [ TemplateLibraryParam "bucket" "The bucket's id, a string."
        , TemplateLibraryParam "label" "The button's text."
        ]
    , tlActions = ["buckette:freeze-bucket"]
    , tlSource =
        ".button(action(\"on-click\", \"buckette:freeze-bucket\", {\"bucket\": $ctx.bucket}), $ctx.label)"
    }

-- | @buckette\/garden@: a timeline of where time went, one glyph per
-- bucket on lanes. The reference is a
-- personal "garden" dashboard: lanes by kind of work, a log time axis
-- from ten years ago (left) to now (right), each project a glyph placed
-- at its last activity, sized by its hours of work, with a thin tail back
-- to when it began.
--
-- __What it reads.__ A Template widget's own bucket list (@bucketTitle@,
-- @bucketId@, @bucketMetadata@, @bucketResources@) plus the two derived
-- day counts the context carries since this feature: @bucketAgeDays@
-- (since the bucket was created) and @bucketIdleDays@ (since it was last
-- written to: a consume, a refill or an edit; it is @bucketUpdatedAt@,
-- not a per-bucket stats read, so a dashboard of 200 buckets costs no
-- extra call). Both go through @real@, as every context number must.
--
-- __Hours__ are what has left the dimension, divided by 60: with a
-- capacity, @raMaximum - raCurrent@; without one, the balance below zero
-- (a Reporting dimension that starts at 0 and is consumed from). Nothing
-- below zero hours. The dimension is the author's (@minutes@ in the
-- garden timeline recipe).
--
-- __The lane__ is the metadata value under the key given (@lane@ in the
-- recipe), @other@ when absent; lanes are sorted by name and coloured and
-- shaped by their rank (six classes, cycling). Two more metadata keys are
-- fixed: @to-finish@ and @worth-a-look@, @true@ to mark the glyph.
--
-- __The log axis has no logarithm to lean on__: tramaj's arithmetic
-- profile has no @log@, @pow@ or @sqrt@, so @log2@ is a fold over a
-- table of powers of two with a quadratic correction inside the octave
-- (worst error about 0.01 octave, invisible at this size), and the glyph
-- diameter's square root is ten Newton steps in a fold. Both are the
-- gaps noted on the feature; a builtin would replace them, not change a
-- template.
--
-- __Layout is the Console's CSS__ (@style.css@, "TRAMAJ LIBRARIES:
-- garden"): the library emits class names and, inline, only a left
-- position in percent of the lane, a tail's left and width, and a
-- glyph's size in pixels. Items of a lane fall on three staggered rows
-- in turn, so neighbours overlap less; a glyph past 72 % carries its
-- label on its left. A glyph is a button carrying @buckette:open-bucket@,
-- so it opens the bucket where that key is dispatched (a Template widget
-- of the connected tenant) and is inert elsewhere, like
-- @buckette\/open-bucket@.
gardenLibrary :: TemplateLibrary
gardenLibrary =
  TemplateLibrary
    { tlName = "buckette/garden"
    , tlDescription =
        "A timeline of where time went: one glyph per bucket, on lanes, over a log time axis from ten years ago to now. "
          <> "Use in a Template widget: import(\"buckette/garden\", {\"buckets\": $ctx.buckets, \"dimension\": \"minutes\", \"lane\": \"lane\"}).rendered. "
          <> "A glyph sits at the bucket's last activity (bucketIdleDays), is sized by the hours that left the dimension (minutes / 60), and trails a tail back to when the bucket was created (bucketAgeDays); "
          <> "a bucket without the dimension is left out. The lane is the bucket's metadata value under the key given (\"other\" when absent); "
          <> "metadata to-finish: true draws an inner ring and worth-a-look: true a gold ring; under an hour draws hollow. "
          <> "The chips above name the busiest buckets quiet for a month or more. A click on a glyph opens the bucket, where bucket actions are on."
    , tlParameters =
        [ TemplateLibraryParam "buckets" "The buckets to draw, as a Template widget's $ctx.buckets gives them (bucketTitle, bucketId, bucketMetadata, bucketResources, bucketAgeDays, bucketIdleDays)."
        , TemplateLibraryParam "dimension" "The dimension whose consumption is the time spent, in minutes, a string such as \"minutes\"."
        , TemplateLibraryParam "lane" "The metadata key whose value is the bucket's lane, a string such as \"lane\"."
        ]
    , tlActions = ["buckette:open-bucket"]
    , tlSource =
        T.unlines
          [ "@dim = $ctx.dimension"
          , "@lane-key = $ctx.lane"
          , "@pows = [{\"p\": 0.5, \"e\": -1.0}, {\"p\": 1.0, \"e\": 0.0}, {\"p\": 2.0, \"e\": 1.0}, {\"p\": 4.0, \"e\": 2.0}, {\"p\": 8.0, \"e\": 3.0}, {\"p\": 16.0, \"e\": 4.0}, {\"p\": 32.0, \"e\": 5.0}, {\"p\": 64.0, \"e\": 6.0}, {\"p\": 128.0, \"e\": 7.0}, {\"p\": 256.0, \"e\": 8.0}, {\"p\": 512.0, \"e\": 9.0}, {\"p\": 1024.0, \"e\": 10.0}, {\"p\": 2048.0, \"e\": 11.0}, {\"p\": 4096.0, \"e\": 12.0}]"
          , "@frac-log = (f) => sum($f, product(0.34, $f, sum(1.0, negate($f))))"
          , "@log2 = (x) => fold($pows, 0.0, (acc, t) => branch($acc, lte($t.p, $x), sum($t.e, $frac-log(sum(quotient($x, $t.p), -1.0)))))"
          , "@clamp = (d) => branch($d, lt($d, 0.5), 0.5, gt($d, 3650.0), 3650.0)"
          , "@lo = $log2(0.5)"
          , "@hi = $log2(3650.0)"
          , "@xpos = (d) => product(100.0, quotient(sum($hi, negate($log2($clamp($d)))), sum($hi, negate($lo))))"
          , "@pct = (x) => format-number($x, 2, \"\") <> \"%\""
          , "@spent-of = (ra) => branch(negate(real($ra.raCurrent)), not(eq(lookup($ra, \"raMaximum\", null), null)), sum(real(lookup($ra, \"raMaximum\", 0)), negate(real($ra.raCurrent))))"
          , "@hours-of = (ra) => quotient(branch($spent-of($ra), lt($spent-of($ra), 0.0), 0.0), 60.0)"
          , "@rows = map(filter($ctx.buckets, (b) => has($b.bucketResources, $dim)), (b) => {"
          , "  \"id\": $b.bucketId,"
          , "  \"name\": $b.bucketTitle,"
          , "  \"lane\": str(lookup($b.bucketMetadata, $lane-key, \"other\")),"
          , "  \"hours\": $hours-of(lookup($b.bucketResources, $dim, {})),"
          , "  \"age\": real($b.bucketAgeDays),"
          , "  \"idle\": real($b.bucketIdleDays),"
          , "  \"finish\": eq(lookup($b.bucketMetadata, \"to-finish\", false), true),"
          , "  \"look\": eq(lookup($b.bucketMetadata, \"worth-a-look\", false), true)"
          , "})"
          , "@lane-names = sort-by(fold(map($rows, (r) => $r.lane), [], (acc, l) => branch(append($acc, $l), gt(cardinality(filter($acc, (x) => eq($x, $l))), 0), $acc)), (l) => $l)"
          , "@lanes = fold($lane-names, [], (acc, l) => append($acc, {\"name\": $l, \"i\": cardinality($acc), \"rows\": sort-by-descending(filter($rows, (r) => eq($r.lane, $l)), (r) => $r.idle)}))"
          , "@lane-index = (name) => fold($lanes, 0, (acc, l) => branch($acc, eq($l.name, $name), $l.i))"
          , "@colour = (i) => \"tl-garden-c\" <> str(modulo($i, 6))"
          , "@sqrt = (x) => fold([1, 2, 3, 4, 5, 6, 7, 8, 9, 10], sum(1.0, quotient($x, 2.0)), (g, i) => quotient(sum($g, quotient($x, $g)), 2.0))"
          , "@size = (h) => branch(sum(10.0, product(4.0, $sqrt($h))), gt(sum(10.0, product(4.0, $sqrt($h))), 48.0), 48.0)"
          , "@ago = (d) => branch(\"`round($d)`d\", lt($d, 1.0), \"today\", gte($d, 365.0), \"`round(quotient($d, 365.0))`y\", gte($d, 60.0), \"`round(quotient($d, 30.0))`mo\", gte($d, 14.0), \"`round(quotient($d, 7.0))`w\")"
          , "@when = (d) => branch(\"`$ago($d)` ago\", lt($d, 1.0), \"today\")"
          , "@hours-text = (h) => branch(\"~`round($h)`h\", lt($h, 1.0), \"`round(product($h, 60.0))`min\")"
          , "@take = (xs, n) => fold($xs, [], (acc, x) => branch($acc, lt(cardinality($acc), $n), append($acc, $x)))"
          , "@placed = (rs) => fold($rs, [], (acc, r) => append($acc, {\"r\": $r, \"row\": modulo(cardinality($acc), 3)}))"
          , "@mods = (r) => branch(\"\", lt($r.hours, 1.0), \" tl-garden-hollow\") <> branch(\"\", $r.finish, \" tl-garden-finish\") <> branch(\"\", $r.look, \" tl-garden-look\")"
          , "@tail = (p) => .span(class: \"tl-garden-tail tl-garden-row-`$p.row`\", style: \"left: `$pct($xpos($p.r.age))`; width: `$pct(sum($xpos($p.r.idle), negate($xpos($p.r.age))))`\")"
          , "@px = (x) => format-number($x, 1, \"\") <> \"px\""
          , "@glyph-style = (p) => \"width: `$px($size($p.r.hours))`; height: `$px($size($p.r.hours))`; margin-\" <> branch(\"left\", gt($xpos($p.r.idle), 72.0), \"right\") <> \": -`$px(quotient($size($p.r.hours), 2.0))`\""
          , "@item = (p) => .div(class: \"tl-garden-item tl-garden-row-`$p.row`\" <> branch(\"\", gt($xpos($p.r.idle), 72.0), \" tl-garden-flip\"), style: \"left: `$pct($xpos($p.r.idle))`\","
          , "  .button(class: \"tl-garden-glyph\" <> $mods($p.r), style: $glyph-style($p), title: \"`$p.r.name`: `$hours-text($p.r.hours)`, last active `$when($p.r.idle)`, began `$when($p.r.age)`\", action(\"on-click\", \"buckette:open-bucket\", {\"bucket\": $p.r.id})),"
          , "  .span(class: \"tl-garden-label\", $p.r.name))"
          , "@ticks = [{\"d\": 3650.0, \"t\": \"10 years\"}, {\"d\": 1095.0, \"t\": \"3 years\"}, {\"d\": 365.0, \"t\": \"1 year\"}, {\"d\": 90.0, \"t\": \"3 months\"}, {\"d\": 30.0, \"t\": \"1 month\"}, {\"d\": 7.0, \"t\": \"1 week\"}, {\"d\": 0.5, \"t\": \"now\"}]"
          , "@grid = map($ticks, (t) => .span(class: \"tl-garden-grid\", style: \"left: `$pct($xpos($t.d))`\"))"
          , "@lane = (l) => .section(class: \"tl-garden-lane \" <> $colour($l.i),"
          , "  .h4(class: \"tl-garden-lane-name\", $l.name),"
          , "  .div(class: \"tl-garden-lane-body\", $grid, map($placed($l.rows), (p) => .($tail($p), $item($p)))))"
          , "@quiet = $take(sort-by-descending(filter($rows, (r) => and(gte($r.hours, 2.0), gte($r.idle, 30.0))), (r) => $r.hours), 5)"
          , "@garden = .div(class: \"tl-garden\","
          , "  .div(class: \"tl-garden-chips\", map($quiet, (r) => .span(class: \"tl-garden-chip \" <> $colour($lane-index($r.lane)), .span(class: \"tl-garden-swatch\"), \" `$r.name` \", .span(class: \"tl-garden-chip-meta\", \"`$hours-text($r.hours)` \\u{00B7} quiet `$ago($r.idle)`\")))),"
          , "  .div(class: \"tl-garden-axis\", map($ticks, (t) => .span(class: \"tl-garden-tick\", style: \"left: `$pct($xpos($t.d))`\", $t.t))),"
          , "  map($lanes, (l) => $lane($l)),"
          , "  .div(class: \"tl-garden-legend\","
          , "    map($lanes, (l) => .span(class: \"tl-garden-legend-lane \" <> $colour($l.i), .span(class: \"tl-garden-swatch\"), $l.name)),"
          , "    .span(class: \"tl-garden-legend-note\", \"size = hours of work \\u{00B7} position = last activity \\u{00B7} tail = since it began \\u{00B7} hollow = under an hour \\u{00B7} ring = to finish \\u{00B7} gold ring = worth a look\")))"
          , "branch($garden, eq(cardinality($rows), 0), .p(class: \"tl-garden-empty\", \"No bucket here has the dimension `$dim`.\"))"
          ]
    }

-- | @buckette\/console@: links into the user Console, for a message that
-- leaves it (a forwarder's Slack, Discord or PagerDuty message).
--
-- Its parameters are the two halves of a forwarder template's context it
-- needs, @import("buckette\/console", {"console": $ctx.console, "event":
-- $ctx.event})@, of which it reads @console.url@, @event.tenant_id@ and
-- @event.bucket_id@. (Not @import(..., $ctx)@ as the spec first wrote: an
-- import's parameters are an object literal in tramaj 0.4's grammar.) Each URL is @null@ when the
-- Console URL or an id it needs is missing or @null@, so a template can
-- offer the link only when there is one. The ids are not percent-encoded:
-- core's ids are UUIDs, and the notifier's link filter refuses anything with
-- whitespace, @<@, @>@ or @|@ whatever this builds.
--
-- @lookup@, not a path, for every field below the two parameters, so that a
-- context without a Console URL or a bucket gives @null@ rather than an
-- error; the two parameters themselves are read by path, so leaving one out
-- is an error naming the library (the contract test).
consoleLibrary :: TemplateLibrary
consoleLibrary =
  TemplateLibrary
    { tlName = "buckette/console"
    , tlDescription =
        "Links into the buckette Console for the event a forwarder template is given. "
          <> "Use: import(\"buckette/console\", {\"console\": $ctx.console, \"event\": $ctx.event}).rendered, the bucket's page or null. "
          <> "Bound once (@console = import(\"buckette/console\", {\"console\": $ctx.console, \"event\": $ctx.event})), it gives $console.vals.bucket-url, "
          <> "$console.vals.tenant-url and $console.vals.bucket-url-of(<bucket id>) for another bucket of the tenant; "
          <> "each is null when the Console URL or an id it needs is missing."
    , tlParameters =
        [ TemplateLibraryParam "console" "An object whose url is the Console's address without a trailing /, or null."
        , TemplateLibraryParam "event" "The event envelope; tenant_id and bucket_id are read from it."
        ]
    , tlActions = []
    , tlSource =
        T.unlines
          [ "@bucket-url-of = (id) => branch(lookup($ctx.console, \"url\", null) <> \"/console/\" <> lookup($ctx.event, \"tenant_id\", null) <> \"/bucket/\" <> $id, or(eq(lookup($ctx.console, \"url\", null), null), eq(lookup($ctx.event, \"tenant_id\", null), null), eq($id, null)), null)"
          , "@tenant-url = branch(lookup($ctx.console, \"url\", null) <> \"/console/\" <> lookup($ctx.event, \"tenant_id\", null), or(eq(lookup($ctx.console, \"url\", null), null), eq(lookup($ctx.event, \"tenant_id\", null), null)), null)"
          , "@bucket-url = $bucket-url-of(lookup($ctx.event, \"bucket_id\", null))"
          , "$bucket-url"
          ]
    }

-- | A library by the path segments after @\/lib\/tramaj\/@, so
-- @["buckette", "logo"]@ is @buckette\/logo@.
lookupTemplateLibrary :: [Text] -> Maybe TemplateLibrary
lookupTemplateLibrary segments = find ((== name) . tlName) templateLibraries
  where
    name = T.intercalate "/" segments

-- | 'templateLibraries', parsed once. A 'Left' is a bug in this module,
-- which the unit suites catch; it is still data rather than an exception,
-- so a bad library cannot turn a preview into a 500 with no body.
templateLibraryTable :: Either [Text] LibraryTable
templateLibraryTable = case partitionEithers (map parseOne templateLibraries) of
  ([], parsed) -> Right (Map.fromList parsed)
  (errors, _) -> Left errors
  where
    parseOne library = case parseProgram (tlSource library) of
      Left bundle -> Left (tlName library <> ": " <> T.pack (errorBundlePretty bundle))
      Right program -> Right (tlName library, program)

-- | The action keys a library can emit, read off its source without running
-- it, imports of other libraries followed. This is what 'tlActions' has to
-- equal.
libraryActionKeys :: TemplateLibrary -> Either Text [Text]
libraryActionKeys library = do
  table <- either (Left . T.intercalate "; ") Right templateLibraryTable
  program <- maybe (Left ("not in the table: " <> tlName library)) Right (Map.lookup (tlName library) table)
  pure (Set.toAscList (deepActionKeys table program))
