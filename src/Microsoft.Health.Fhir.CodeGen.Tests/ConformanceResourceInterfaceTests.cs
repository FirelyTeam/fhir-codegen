// <copyright file="ConformanceResourceInterfaceTests.cs" company="Microsoft Corporation">
//     Copyright (c) Microsoft Corporation. All rights reserved.
//     Licensed under the MIT License (MIT). See LICENSE in the repo root for license information.
// </copyright>

using System.Collections.Concurrent;
using System.IO;
using FluentAssertions;
using Hl7.Fhir.Model;
using Microsoft.Health.Fhir.CodeGen.Language.Firely;
using Microsoft.Health.Fhir.CodeGen.Loader;
using Microsoft.Health.Fhir.CodeGen.Models;
using Microsoft.Health.Fhir.CodeGenCommon.FhirExtensions;
using Task = System.Threading.Tasks.Task;

namespace Microsoft.Health.Fhir.CodeGen.Tests;

/// <summary>
/// Tests for the generated IConformanceResource / IVersionableConformanceResource declarations of the
/// canonical resources (FirelyTeam/firely-net-sdk#3761).
/// </summary>
public class ConformanceResourceInterfaceTests
{
    private const string _fileName = "ConformanceResourceInterfaces.cs";
    private const string _canonicalResourceFileName = "ICanonicalResource.cs";

    /// <summary>The loaded definitions and the generated files of interest (null when not written).</summary>
    private record Generation(DefinitionCollection Definitions, Dictionary<string, string?> Files);

    /// <summary>Load and generate each release once for all tests in this class.</summary>
    private static readonly ConcurrentDictionary<string, Lazy<Task<Generation>>> _generations = new();

    [Theory]
    [Trait("Category", "Generation")]
    [InlineData("R3")]
    [InlineData("R4")]
    public async Task CodegenSuperExtensionIsLoaded(string release)
    {
        DefinitionCollection dc = (await GetGeneration(release)).Definitions;

        Extension? super = dc.ResourcesByName["Measure"].BaseDefinitionElement.GetExtension(CommonDefinitions.ExtUrlCodegenSuper);

        super.Should().NotBeNull();
        super!.Value.Should().BeOfType<FhirString>()
            .Which.Value.Should().Be("MetadataResource");

        dc.ResourcesByName["Patient"].BaseDefinitionElement.GetExtension(CommonDefinitions.ExtUrlCodegenSuper)
            .Should().BeNull();
    }

    [Fact]
    [Trait("Category", "Generation")]
    public async Task R3DeclaresTheMarkedResources()
    {
        string generated = await Generate("R3");

        generated.Should().Contain("public partial class Measure : IVersionableConformanceResource;");
        generated.Should().Contain("public partial class ServiceDefinition : IVersionableConformanceResource;");

        // CompartmentDefinition has no version element in STU3
        generated.Should().Contain("public partial class CompartmentDefinition : IConformanceResource;");

        // DataElement has a version, but neither description nor purpose
        generated.Should().Contain("public partial class DataElement : IVersionableConformanceResource\n");
        generated.Should().Contain("Hl7.Fhir.Model.Markdown? IConformanceResource.PurposeElement");
        generated.Should().Contain("\"Resource DataElement does not implement IConformanceResource.description\"");

        generated.Should().NotContain("class Patient");
    }

    [Fact]
    [Trait("Category", "Generation")]
    public async Task R4DeclaresTheMarkedResources()
    {
        string generated = await Generate("R4");

        generated.Should().Contain("public partial class Measure : IVersionableConformanceResource;");
        generated.Should().Contain("public partial class ChargeItemDefinition : IVersionableConformanceResource\n");
        generated.Should().Contain("string? IConformanceResource.Name");
        generated.Should().Contain("\"Resource ChargeItemDefinition does not implement IConformanceResource.name\"");

        // NamingSystem has no url before R5; the SDK implements it by hand, so it gets no stub
        generated.Should().Contain("public partial class NamingSystem : IConformanceResource\n");
        generated.Should().NotContain("Resource NamingSystem does not implement IConformanceResource.url");

        // these are generated in the shared conformance subset, not in the satellite
        generated.Should().NotContain("class StructureDefinition ");

        // these have url and version, but are not canonical resources
        generated.Should().NotContain("class Contract ");
        generated.Should().NotContain("class Device ");
        generated.Should().NotContain("class DeviceDefinition ");
    }

    [Fact]
    [Trait("Category", "Generation")]
    public async Task R4BHasNoMarkersAndGetsNoDeclarations()
    {
        (await GetGeneration("R4B")).Files[_fileName].Should().BeNull();
    }

    [Fact]
    [Trait("Category", "Generation")]
    public async Task R5DeclaresTheImplementersOfCanonicalResource()
    {
        Generation generation = await GetGeneration("R5");
        string generated = generation.Files[_fileName]!;

        generated.Should().Contain("public partial class Measure : IVersionableConformanceResource;");
        generated.Should().Contain("public partial class NamingSystem : IVersionableConformanceResource;");

        // EvidenceReport has no version element
        generated.Should().Contain("public partial class EvidenceReport : IConformanceResource\n");

        // MedicationKnowledge.name exists, but is a list
        generated.Should().Contain("MedicationKnowledge.NameElement is incompatible with IConformanceResource.name.");

        string canonicalResource = generation.Files[_canonicalResourceFileName]!;

        canonicalResource.Should().Contain("public interface ICanonicalResource : Hl7.Fhir.Model.IConformanceResource");
        canonicalResource.Should().Contain("new string? Url { get; set; }");
        canonicalResource.Should().Contain("new Hl7.Fhir.Model.Markdown? PurposeElement { get; set; }");

        // version is not part of IConformanceResource
        canonicalResource.Should().Contain("    string? Version { get; set; }");
    }

    private static Task<Generation> GetGeneration(string release) =>
        _generations.GetOrAdd(release, r => new Lazy<Task<Generation>>(() => LoadAndGenerate(r))).Value;

    private static async Task<string> Generate(string release) =>
        (await GetGeneration(release)).Files[_fileName] ?? throw new Exception($"{_fileName} was not generated for {release}");

    private static async Task<Generation> LoadAndGenerate(string release)
    {
        string[] entries = release switch
        {
            "R3" => TestCommon.EntriesR3,
            "R4" => TestCommon.EntriesR4,
            "R4B" => TestCommon.EntriesR4B,
            "R5" => TestCommon.EntriesR5,
            _ => throw new ArgumentException($"Unknown release: {release}"),
        };

        PackageLoader loader = new(new() { FhirCacheDirectory = GenerationTestBase.CachePath });
        DefinitionCollection dc = await loader.LoadPackages(entries)
            ?? throw new Exception($"Failed to load FHIR {release}");

        string directory = Path.Combine(Path.GetTempPath(), "fhir-codegen-tests", $"conformance-{release}-{Guid.NewGuid():N}");

        try
        {
            FirelyGenOptions options = new()
            {
                Subset = CSharpFirelyCommon.GenSubset.Satellite,
                OutputDirectory = directory,
            };

            new CSharpFirely2().Export(options, dc);

            // the writer uses the platform newline; normalize so the assertions hold on every OS
            Dictionary<string, string?> files = [];

            foreach (string name in new[] { _fileName, _canonicalResourceFileName })
            {
                string path = Path.Combine(directory, "Generated", name);
                files[name] = File.Exists(path) ? File.ReadAllText(path).ReplaceLineEndings("\n") : null;
            }

            return new Generation(dc, files);
        }
        finally
        {
            if (Directory.Exists(directory))
            {
                Directory.Delete(directory, recursive: true);
            }
        }
    }
}
