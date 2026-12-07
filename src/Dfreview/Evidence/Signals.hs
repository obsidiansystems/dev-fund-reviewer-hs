-- | The evidence check asks, for each item of the checklist, a question
-- that code can answer from what the review has read. Each question is a
-- signal. This module maps each signal of the checklist to the function
-- that answers it; the functions are in "Dfreview.Evidence.Signals.Report"
-- and "Dfreview.Evidence.Signals.Kinds". Whether an item applies at all is
-- decided by "Dfreview.Evidence.Signals.Conditions".
module Dfreview.Evidence.Signals
  ( Facts (..)
  , factsOf
  , Answer (..)
  , signal
  , condition
  ) where

import Dfreview.Evidence.Checklist.Words (Signal (..))
import Dfreview.Evidence.Signals.Assurances
import Dfreview.Evidence.Signals.Conditions (condition)
import Dfreview.Evidence.Signals.Facts (Answer (..), Facts (..), factsOf)
import Dfreview.Evidence.Signals.Kinds
import Dfreview.Evidence.Signals.Report

-- | Whether the report gives what the item asks, or why not.
signal :: Signal -> Facts -> Answer
signal = \case
  SignalNamedVersion -> namedVersion
  SignalEvidenceMap -> evidenceMap
  SignalLinksOpen -> linksOpen
  SignalAmendment -> amendment
  SignalTestSteps -> testSteps
  SignalVersionsStated -> versionsStated
  SignalNamedFiles -> namedFiles
  SignalPackagePublished -> packagePublished
  SignalSampleOutput -> sampleOutput
  SignalTestsExplained -> testsExplained
  SignalDocsMatch -> docsMatch
  SignalNodeSteps -> nodeSteps
  SignalDeploymentUrl -> deploymentUrl
  SignalWalletShown -> walletShown
  SignalRecording -> recording
  SignalDocsEntry -> docsEntry
  SignalUpstreamPrs -> upstreamPrs
  SignalSecurityReview -> securityReview
  SignalAuditReport -> auditReport
  SignalAdopters -> adopters
  SignalUsageSources -> usageSources
  SignalPartClaimed -> partClaimed
  SignalPrivateDeclared -> privateDeclared
  SignalMaintenanceLines -> maintenanceLines
  SignalPerformanceRun -> performanceRun
