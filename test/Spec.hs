-- | Every spec of the project, in one program. A new spec module is added
-- here and to the test suite of the cabal file.
module Main (main) where

import Dfreview.Agent.BudgetSpec qualified
import Dfreview.Agent.LoopSpec qualified
import Dfreview.Agent.ModelSpec qualified
import Dfreview.Agent.PassesSpec qualified
import Dfreview.Agent.RunSettingsSpec qualified
import Dfreview.Agent.StateSpec qualified
import Dfreview.Agent.Tools.AnswersSpec qualified
import Dfreview.Agent.Tools.ChangesSpec qualified
import Dfreview.Agent.Tools.CommonSpec qualified
import Dfreview.Agent.Tools.DecideSpec qualified
import Dfreview.Agent.Tools.ReadSpec qualified
import Dfreview.Agent.Tools.VerdictsSpec qualified
import Dfreview.Agent.WireSpec qualified
import Dfreview.ArtifactSpec qualified
import Dfreview.AsOfSpec qualified
import Dfreview.Board.GitHub.AnswersSpec qualified
import Dfreview.Board.GitHubSpec qualified
import Dfreview.BoardSpec qualified
import Dfreview.ChampionSpec qualified
import Dfreview.Checks.AmountsSpec qualified
import Dfreview.Checks.AttestationsSpec qualified
import Dfreview.Checks.CiSpec qualified
import Dfreview.Checks.DeliveredSpec qualified
import Dfreview.Checks.FilesSpec qualified
import Dfreview.Checks.HiddenSpec qualified
import Dfreview.Checks.LicenseSpec qualified
import Dfreview.Checks.LinksSpec qualified
import Dfreview.Checks.NamesSpec qualified
import Dfreview.Checks.OnChainSpec qualified
import Dfreview.Checks.RefsSpec qualified
import Dfreview.Checks.ReportSpec qualified
import Dfreview.Checks.ReposSpec qualified
import Dfreview.Checks.TestReadsSpec qualified
import Dfreview.Checks.UnfinishedSpec qualified
import Dfreview.Checks.UsageSpec qualified
import Dfreview.Checks.VersionsSpec qualified
import Dfreview.Config.LimitsSpec qualified
import Dfreview.EnvironmentSpec qualified
import Dfreview.Eval.BeaconSpec qualified
import Dfreview.Eval.CliSpec qualified
import Dfreview.Eval.CommandsSpec qualified
import Dfreview.Eval.CompositionSpec qualified
import Dfreview.Eval.DrawSpec qualified
import Dfreview.Eval.FrameSpec qualified
import Dfreview.Eval.GateSpec qualified
import Dfreview.Eval.GuardSpec qualified
import Dfreview.Eval.LedgerSpec qualified
import Dfreview.Eval.OutcomeSpec qualified
import Dfreview.Eval.PlanSpec qualified
import Dfreview.Eval.PoolSpec qualified
import Dfreview.Eval.RunSpec qualified
import Dfreview.Eval.Score.M1Spec qualified
import Dfreview.Eval.ScoreSpec qualified
import Dfreview.Eval.Sheet.PublicationSpec qualified
import Dfreview.Eval.Sheet.RevealSpec qualified
import Dfreview.Eval.SheetSpec qualified
import Dfreview.Evidence.ArtifactsSpec qualified
import Dfreview.Evidence.ChecklistSpec qualified
import Dfreview.Evidence.DecideSpec qualified
import Dfreview.Evidence.KindsSpec qualified
import Dfreview.Evidence.SignalsSpec qualified
import Dfreview.FingerprintSpec qualified
import Dfreview.Gates.ChampionSpec qualified
import Dfreview.Gates.ConfigSpec qualified
import Dfreview.Gates.DepsSpec qualified
import Dfreview.Gates.FactsSpec qualified
import Dfreview.Gates.VoteSpec qualified
import Dfreview.GatesSpec qualified
import Dfreview.GitHubSpec qualified
import Dfreview.GranteesSpec qualified
import Dfreview.Host.Admin.CheckSpec qualified
import Dfreview.Host.Admin.DownloadSpec qualified
import Dfreview.Host.Admin.EgressSpec qualified
import Dfreview.Host.Admin.IptablesSpec qualified
import Dfreview.Host.Admin.LocalnetPullSpec qualified
import Dfreview.Host.Admin.ReapSpec qualified
import Dfreview.Host.Admin.SliceSpec qualified
import Dfreview.Host.ConfigSpec qualified
import Dfreview.Host.OidcSpec qualified
import Dfreview.Host.PlanSpec qualified
import Dfreview.Host.Queue.StoreSpec qualified
import Dfreview.Host.QueueSpec qualified
import Dfreview.Host.RunSpec qualified
import Dfreview.HttpSpec qualified
import Dfreview.Job.AssessSpec qualified
import Dfreview.Job.ChecksSpec qualified
import Dfreview.Job.GatesSpec qualified
import Dfreview.Job.ManifestSpec qualified
import Dfreview.Job.RequirementsCollectionSpec qualified
import Dfreview.Job.RouteSpec qualified
import Dfreview.Job.SandboxSpec qualified
import Dfreview.Job.StartSpec qualified
import Dfreview.Job.VerifySpec qualified
import Dfreview.JsonSpec qualified
import Dfreview.KindSpec qualified
import Dfreview.Markdown.HtmlSpec qualified
import Dfreview.Markdown.TagsSpec qualified
import Dfreview.MarkdownSpec qualified
import Dfreview.Marks.IssueSpec qualified
import Dfreview.MarksSpec qualified
import Dfreview.MonthlyTotalsSpec qualified
import Dfreview.Page.DocumentSpec qualified
import Dfreview.Page.PostSpec qualified
import Dfreview.Page.PullSpec qualified
import Dfreview.Page.VideoSpec qualified
import Dfreview.PageSpec qualified
import Dfreview.PdfSpec qualified
import Dfreview.PeopleSpec qualified
import Dfreview.Post.EscapeSpec qualified
import Dfreview.Post.InputSpec qualified
import Dfreview.Post.PolicySpec qualified
import Dfreview.Post.RecheckSpec qualified
import Dfreview.Post.RenderSpec qualified
import Dfreview.RegexSpec qualified
import Dfreview.RegistrySpec qualified
import Dfreview.Sandbox.DiskSpec qualified
import Dfreview.Sandbox.DockerSpec qualified
import Dfreview.Sandbox.ImagesSpec qualified
import Dfreview.Sandbox.Localnet.AttachSpec qualified
import Dfreview.Sandbox.Localnet.HealthSpec qualified
import Dfreview.Sandbox.Localnet.ProvisionSpec qualified
import Dfreview.Sandbox.Localnet.TreeSpec qualified
import Dfreview.Sandbox.LocalnetSpec qualified
import Dfreview.Sandbox.NamesSpec qualified
import Dfreview.Sandbox.Output.Counts.CabalSpec qualified
import Dfreview.Sandbox.Output.CountsSpec qualified
import Dfreview.Sandbox.Output.NeedsSpec qualified
import Dfreview.Sandbox.Output.Reports.CommonSpec qualified
import Dfreview.Sandbox.Output.Reports.DamlScriptSpec qualified
import Dfreview.Sandbox.Output.Reports.ErrorSpec qualified
import Dfreview.Sandbox.Output.Reports.JvmSpec qualified
import Dfreview.Sandbox.Output.Reports.NodeTestSpec qualified
import Dfreview.Sandbox.Output.ReportsSpec qualified
import Dfreview.Sandbox.OutputSpec qualified
import Dfreview.Sandbox.Plan.CabalSpec qualified
import Dfreview.Sandbox.Plan.CommonSpec qualified
import Dfreview.Sandbox.Plan.DamlNeededSpec qualified
import Dfreview.Sandbox.Plan.DamlPackagesSpec qualified
import Dfreview.Sandbox.Plan.DamlScriptSpec qualified
import Dfreview.Sandbox.Plan.DamlShimSpec qualified
import Dfreview.Sandbox.PlanSpec qualified
import Dfreview.Sandbox.Proxy.LogsSpec qualified
import Dfreview.Sandbox.ProxySpec qualified
import Dfreview.Sandbox.Session.RunSpec qualified
import Dfreview.Sandbox.Session.UsageSpec qualified
import Dfreview.Sandbox.SessionSpec qualified
import Dfreview.Sandbox.ShellSpec qualified
import Dfreview.Sandbox.SigningSpec qualified
import Dfreview.Sandbox.TemplatesSpec qualified
import Dfreview.Spec.CriteriaSpec qualified
import Dfreview.Spec.ProposalFileSpec qualified
import Dfreview.Spec.ProposalSpec qualified
import Dfreview.Spec.RealProposalsSpec qualified
import Dfreview.Spec.ReferenceSpec qualified
import Dfreview.Spec.ScopeSpec qualified
import Dfreview.Spec.SectionsSpec qualified
import Dfreview.Spec.SentencesSpec qualified
import Dfreview.SpecSpec qualified
import Dfreview.StandInSpec qualified
import Dfreview.StateSpec qualified
import Dfreview.StepsSpec qualified
import Dfreview.TextSpec qualified
import Dfreview.TomlSpec qualified
import Dfreview.Trigger.CommandsSpec qualified
import Dfreview.Trigger.FactsSpec qualified
import Dfreview.Trigger.HistorySpec qualified
import Dfreview.Trigger.PayloadSpec qualified
import Dfreview.Trigger.RedecideSpec qualified
import Dfreview.Trigger.StatusSpec qualified
import Dfreview.TriggerSpec qualified
import Dfreview.Types.ArtifactsSpec qualified
import Dfreview.Types.CheckSpec qualified
import Dfreview.Types.EvidenceSpec qualified
import Dfreview.Types.FindingsSpec qualified
import Dfreview.Types.MilestoneSpec qualified
import Dfreview.Types.SandboxSpec qualified
import Dfreview.Verify.Claims.CommonSpec qualified
import Dfreview.Verify.Claims.RunsSpec qualified
import Dfreview.Verify.ClaimsSpec qualified
import Dfreview.Verify.SourcesSpec qualified
import Dfreview.Verify.TrustSpec qualified
import Dfreview.Verify.VerdictsSpec qualified
import Dfreview.Verify.WordingSpec qualified
import Dfreview.Workspace.ArchiveSpec qualified
import Dfreview.WorkspaceSpec qualified
import Dfreview.Write.CheckSpec qualified
import Dfreview.Write.MainSpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  Dfreview.Agent.BudgetSpec.spec
  Dfreview.Agent.LoopSpec.spec
  Dfreview.Agent.ModelSpec.spec
  Dfreview.Agent.PassesSpec.spec
  Dfreview.Agent.RunSettingsSpec.spec
  Dfreview.Agent.StateSpec.spec
  Dfreview.Agent.Tools.AnswersSpec.spec
  Dfreview.Agent.Tools.ChangesSpec.spec
  Dfreview.Agent.Tools.CommonSpec.spec
  Dfreview.Agent.Tools.DecideSpec.spec
  Dfreview.Agent.Tools.ReadSpec.spec
  Dfreview.Agent.Tools.VerdictsSpec.spec
  Dfreview.Agent.WireSpec.spec
  Dfreview.ArtifactSpec.spec
  Dfreview.AsOfSpec.spec
  Dfreview.Board.GitHub.AnswersSpec.spec
  Dfreview.Board.GitHubSpec.spec
  Dfreview.BoardSpec.spec
  Dfreview.ChampionSpec.spec
  Dfreview.Checks.AmountsSpec.spec
  Dfreview.Checks.AttestationsSpec.spec
  Dfreview.Checks.CiSpec.spec
  Dfreview.Checks.DeliveredSpec.spec
  Dfreview.Checks.FilesSpec.spec
  Dfreview.Checks.HiddenSpec.spec
  Dfreview.Checks.LicenseSpec.spec
  Dfreview.Checks.LinksSpec.spec
  Dfreview.Checks.NamesSpec.spec
  Dfreview.Checks.OnChainSpec.spec
  Dfreview.Checks.RefsSpec.spec
  Dfreview.Checks.ReportSpec.spec
  Dfreview.Checks.ReposSpec.spec
  Dfreview.Checks.TestReadsSpec.spec
  Dfreview.Checks.UnfinishedSpec.spec
  Dfreview.Checks.UsageSpec.spec
  Dfreview.Checks.VersionsSpec.spec
  Dfreview.Config.LimitsSpec.spec
  Dfreview.EnvironmentSpec.spec
  Dfreview.Eval.BeaconSpec.spec
  Dfreview.Eval.CliSpec.spec
  Dfreview.Eval.CommandsSpec.spec
  Dfreview.Eval.CompositionSpec.spec
  Dfreview.Eval.DrawSpec.spec
  Dfreview.Eval.FrameSpec.spec
  Dfreview.Eval.GateSpec.spec
  Dfreview.Eval.GuardSpec.spec
  Dfreview.Eval.LedgerSpec.spec
  Dfreview.Eval.PlanSpec.spec
  Dfreview.Eval.PoolSpec.spec
  Dfreview.Eval.OutcomeSpec.spec
  Dfreview.Eval.RunSpec.spec
  Dfreview.Eval.Score.M1Spec.spec
  Dfreview.Eval.ScoreSpec.spec
  Dfreview.Eval.Sheet.PublicationSpec.spec
  Dfreview.Eval.Sheet.RevealSpec.spec
  Dfreview.Eval.SheetSpec.spec
  Dfreview.Evidence.ArtifactsSpec.spec
  Dfreview.Evidence.ChecklistSpec.spec
  Dfreview.Evidence.DecideSpec.spec
  Dfreview.Evidence.KindsSpec.spec
  Dfreview.Evidence.SignalsSpec.spec
  Dfreview.FingerprintSpec.spec
  Dfreview.Gates.ChampionSpec.spec
  Dfreview.Gates.ConfigSpec.spec
  Dfreview.Gates.DepsSpec.spec
  Dfreview.Gates.FactsSpec.spec
  Dfreview.Gates.VoteSpec.spec
  Dfreview.GatesSpec.spec
  Dfreview.GitHubSpec.spec
  Dfreview.GranteesSpec.spec
  Dfreview.Host.Admin.CheckSpec.spec
  Dfreview.Host.Admin.DownloadSpec.spec
  Dfreview.Host.Admin.EgressSpec.spec
  Dfreview.Host.Admin.IptablesSpec.spec
  Dfreview.Host.Admin.LocalnetPullSpec.spec
  Dfreview.Host.Admin.ReapSpec.spec
  Dfreview.Host.Admin.SliceSpec.spec
  Dfreview.Host.ConfigSpec.spec
  Dfreview.Host.OidcSpec.spec
  Dfreview.Host.PlanSpec.spec
  Dfreview.Host.Queue.StoreSpec.spec
  Dfreview.Host.QueueSpec.spec
  Dfreview.Host.RunSpec.spec
  Dfreview.HttpSpec.spec
  Dfreview.Job.AssessSpec.spec
  Dfreview.Job.ChecksSpec.spec
  Dfreview.Job.GatesSpec.spec
  Dfreview.Job.ManifestSpec.spec
  Dfreview.Job.RequirementsCollectionSpec.spec
  Dfreview.Job.RouteSpec.spec
  Dfreview.Job.SandboxSpec.spec
  Dfreview.Job.StartSpec.spec
  Dfreview.Job.VerifySpec.spec
  Dfreview.JsonSpec.spec
  Dfreview.KindSpec.spec
  Dfreview.Markdown.HtmlSpec.spec
  Dfreview.Markdown.TagsSpec.spec
  Dfreview.MarkdownSpec.spec
  Dfreview.Marks.IssueSpec.spec
  Dfreview.MarksSpec.spec
  Dfreview.MonthlyTotalsSpec.spec
  Dfreview.Page.DocumentSpec.spec
  Dfreview.Page.PostSpec.spec
  Dfreview.Page.PullSpec.spec
  Dfreview.Page.VideoSpec.spec
  Dfreview.PageSpec.spec
  Dfreview.PdfSpec.spec
  Dfreview.PeopleSpec.spec
  Dfreview.Post.EscapeSpec.spec
  Dfreview.Post.InputSpec.spec
  Dfreview.Post.PolicySpec.spec
  Dfreview.Post.RecheckSpec.spec
  Dfreview.Post.RenderSpec.spec
  Dfreview.RegexSpec.spec
  Dfreview.RegistrySpec.spec
  Dfreview.Sandbox.DiskSpec.spec
  Dfreview.Sandbox.DockerSpec.spec
  Dfreview.Sandbox.ImagesSpec.spec
  Dfreview.Sandbox.LocalnetSpec.spec
  Dfreview.Sandbox.Localnet.AttachSpec.spec
  Dfreview.Sandbox.Localnet.HealthSpec.spec
  Dfreview.Sandbox.Localnet.ProvisionSpec.spec
  Dfreview.Sandbox.Localnet.TreeSpec.spec
  Dfreview.Sandbox.NamesSpec.spec
  Dfreview.Sandbox.Output.Counts.CabalSpec.spec
  Dfreview.Sandbox.Output.CountsSpec.spec
  Dfreview.Sandbox.Output.NeedsSpec.spec
  Dfreview.Sandbox.Output.Reports.CommonSpec.spec
  Dfreview.Sandbox.Output.Reports.DamlScriptSpec.spec
  Dfreview.Sandbox.Output.Reports.ErrorSpec.spec
  Dfreview.Sandbox.Output.Reports.JvmSpec.spec
  Dfreview.Sandbox.Output.Reports.NodeTestSpec.spec
  Dfreview.Sandbox.Output.ReportsSpec.spec
  Dfreview.Sandbox.OutputSpec.spec
  Dfreview.Sandbox.Plan.CabalSpec.spec
  Dfreview.Sandbox.Plan.CommonSpec.spec
  Dfreview.Sandbox.Plan.DamlNeededSpec.spec
  Dfreview.Sandbox.Plan.DamlPackagesSpec.spec
  Dfreview.Sandbox.Plan.DamlScriptSpec.spec
  Dfreview.Sandbox.Plan.DamlShimSpec.spec
  Dfreview.Sandbox.PlanSpec.spec
  Dfreview.Sandbox.Proxy.LogsSpec.spec
  Dfreview.Sandbox.ProxySpec.spec
  Dfreview.Sandbox.Session.RunSpec.spec
  Dfreview.Sandbox.Session.UsageSpec.spec
  Dfreview.Sandbox.SessionSpec.spec
  Dfreview.Sandbox.ShellSpec.spec
  Dfreview.Sandbox.SigningSpec.spec
  Dfreview.Sandbox.TemplatesSpec.spec
  Dfreview.Spec.CriteriaSpec.spec
  Dfreview.Spec.ProposalFileSpec.spec
  Dfreview.Spec.ProposalSpec.spec
  Dfreview.Spec.RealProposalsSpec.spec
  Dfreview.Spec.ReferenceSpec.spec
  Dfreview.Spec.ScopeSpec.spec
  Dfreview.Spec.SectionsSpec.spec
  Dfreview.Spec.SentencesSpec.spec
  Dfreview.SpecSpec.spec
  Dfreview.StandInSpec.spec
  Dfreview.StateSpec.spec
  Dfreview.StepsSpec.spec
  Dfreview.TextSpec.spec
  Dfreview.TomlSpec.spec
  Dfreview.Trigger.CommandsSpec.spec
  Dfreview.Trigger.FactsSpec.spec
  Dfreview.Trigger.HistorySpec.spec
  Dfreview.Trigger.PayloadSpec.spec
  Dfreview.Trigger.RedecideSpec.spec
  Dfreview.Trigger.StatusSpec.spec
  Dfreview.TriggerSpec.spec
  Dfreview.Types.ArtifactsSpec.spec
  Dfreview.Types.CheckSpec.spec
  Dfreview.Types.EvidenceSpec.spec
  Dfreview.Types.FindingsSpec.spec
  Dfreview.Types.MilestoneSpec.spec
  Dfreview.Types.SandboxSpec.spec
  Dfreview.Verify.Claims.CommonSpec.spec
  Dfreview.Verify.Claims.RunsSpec.spec
  Dfreview.Verify.ClaimsSpec.spec
  Dfreview.Verify.SourcesSpec.spec
  Dfreview.Verify.TrustSpec.spec
  Dfreview.Verify.VerdictsSpec.spec
  Dfreview.Verify.WordingSpec.spec
  Dfreview.Workspace.ArchiveSpec.spec
  Dfreview.WorkspaceSpec.spec
  Dfreview.Write.CheckSpec.spec
  Dfreview.Write.MainSpec.spec
