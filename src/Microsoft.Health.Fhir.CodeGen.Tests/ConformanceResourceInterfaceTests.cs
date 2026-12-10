// <copyright file="ConformanceResourceInterfaceTests.cs" company="Microsoft Corporation">
//     Copyright (c) Microsoft Corporation. All rights reserved.
//     Licensed under the MIT License (MIT). See LICENSE in the repo root for license information.
// </copyright>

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

    [Theory]
    [Trait("Category", "Generation")]
    [InlineData("R3")]
    [InlineData("R4")]
    public async Task CodegenSuperExtensionIsLoaded(string release)
    {
        DefinitionCollection dc = await Load(release);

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
        string directory = await GenerateToDirectory("R4B");

        File.Exists(Path.Combine(directory, "Generated", _fileName)).Should().BeFalse();
    }

    [Fact]
    [Trait("Category", "Generation")]
    public async Task R5DeclaresTheImplementersOfCanonicalResource()
    {
        string directory = await GenerateToDirectory("R5");
        string generated = File.ReadAllText(Path.Combine(directory, "Generated", _fileName));

        generated.Should().Contain("public partial class Measure : IVersionableConformanceResource;");
        generated.Should().Contain("public partial class NamingSystem : IVersionableConformanceResource;");

        // EvidenceReport has no version element
        generated.Should().Contain("public partial class EvidenceReport : IConformanceResource\n");

        // MedicationKnowledge.name exists, but is a list
        generated.Should().Contain("MedicationKnowledge.NameElement is incompatible with IConformanceResource.name.");

        string canonicalResource = File.ReadAllText(Path.Combine(directory, "Generated", "ICanonicalResource.cs"));

        canonicalResource.Should().Contain("public interface ICanonicalResource : Hl7.Fhir.Model.IConformanceResource");
        canonicalResource.Should().Contain("new string? Url { get; set; }");
        canonicalResource.Should().Contain("new Hl7.Fhir.Model.Markdown? PurposeElement { get; set; }");

        // version is not part of IConformanceResource
        canonicalResource.Should().Contain("    string? Version { get; set; }");
    }

    private static async Task<DefinitionCollection> Load(string release)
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
        DefinitionCollection? dc = await loader.LoadPackages(entries);

        return dc ?? throw new Exception($"Failed to load FHIR {release}");
    }

    private static async Task<string> GenerateToDirectory(string release)
    {
        DefinitionCollection dc = await Load(release);

        string directory = Path.Combine(Path.GetTempPath(), "fhir-codegen-tests", $"conformance-{release}-{Guid.NewGuid():N}");

        FirelyGenOptions options = new()
        {
            Subset = CSharpFirelyCommon.GenSubset.Satellite,
            OutputDirectory = directory,
        };

        new CSharpFirely2().Export(options, dc);

        return directory;
    }

    private static async Task<string> Generate(string release) =>
        File.ReadAllText(Path.Combine(await GenerateToDirectory(release), "Generated", _fileName));
}
