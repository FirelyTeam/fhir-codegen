using System.IO;
using System.Text.RegularExpressions;
using FluentAssertions;
using Microsoft.Health.Fhir.CodeGen.Configuration;
using Microsoft.Health.Fhir.CodeGen.Language.Firely;
using Microsoft.Health.Fhir.CodeGen.Loader;
using Microsoft.Health.Fhir.CodeGen.Models;

namespace Microsoft.Health.Fhir.CodeGen.Tests;

public class IgTerminologyGeneratorTests
{
    [Fact]
    public async Task TxIssueTypeHasAllCodes()
    {
        string outDir = Path.Combine(Path.GetTempPath(), "ig-terminology-" + Path.GetRandomFileName());
        PackageLoader loader = new(new ConfigRoot { AutoLoadExpansions = true, ResolvePackageDependencies = true }, new());
        DefinitionCollection dc = (await loader.LoadPackages(["hl7.fhir.uv.tools.r5#1.3.1"]))!;

        new FirelyIgTerminology().Export(new FirelyIgTerminology.FirelyIgTerminologyOptions { OutputDirectory = outDir, Namespace = "Hl7.Fhir.Model.Tools" }, dc);

        string src = File.ReadAllText(Path.Combine(outDir, "TerminologyIssueType.cs"));
        Regex.Matches(src, @"\[EnumLiteral\(""").Count.Should().Be(19);
        src.Should().Contain(@"[EnumLiteral(""cache-id-unknown""), Description(""Unknown Cache"")]");
        File.Exists(Path.Combine(outDir, "SnapshotBehaviorCS.cs")).Should().BeTrue();
        File.Exists(Path.Combine(outDir, "RenderingEngineViewHintsCS.cs")).Should().BeTrue();
        Directory.Delete(outDir, true);
    }
}
