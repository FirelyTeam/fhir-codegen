using System.Text;
using Hl7.Fhir.Model;
using Microsoft.Health.Fhir.CodeGen.Configuration;
using Microsoft.Health.Fhir.CodeGen.Extensions;
using Microsoft.Health.Fhir.CodeGen.FhirExtensions;
using Microsoft.Health.Fhir.CodeGen.Models;
using Microsoft.Health.Fhir.CodeGenCommon.Extensions;
using Microsoft.Health.Fhir.CodeGenCommon.Utils;

namespace Microsoft.Health.Fhir.CodeGen.Language.Firely;

/// <summary>
/// Firely SDK style enums ([FhirEnumeration]/[EnumLiteral]) for the CodeSystems and ValueSets
/// defined in the input IG package (e.g. hl7.fhir.uv.tools.r5), not in the dependencies it resolves.
/// </summary>
public class FirelyIgTerminology : ILanguage
{
    public string Name => "FirelyIgTerminology";

    public Dictionary<string, string> FhirPrimitiveTypeMap => CSharpFirelyCommon.PrimitiveTypeMap;

    public bool IsIdempotent => true;

    public Type ConfigType => typeof(FirelyIgTerminologyOptions);

    public class FirelyIgTerminologyOptions : ConfigGenerate
    {
        // Pick one per package: plain Hl7.Fhir.Model clashes with version-specific SDK enums (e.g. R4 ConceptMapEquivalence)
        [ConfigOption(ArgName = "--namespace", Description = "Namespace for the generated enums.")]
        public string Namespace { get; set; } = "Hl7.Fhir.Model";

        private static ConfigurationOption NamespaceParameter { get; } = new()
        {
            Name = "Namespace",
            DefaultValue = "Hl7.Fhir.Model",
            CliOption = new System.CommandLine.Option<string>("--namespace", "Namespace for the generated enums.")
            {
                Arity = System.CommandLine.ArgumentArity.ZeroOrOne,
                IsRequired = false,
            },
        };

        public override ConfigurationOption[] GetOptions() => [.. base.GetOptions(), NamespaceParameter];

        public override void Parse(System.CommandLine.Parsing.ParseResult parseResult)
        {
            base.Parse(parseResult);
            Namespace = GetOpt(parseResult, NamespaceParameter.CliOption, Namespace);
        }
    }

    // Known corrections for published packages, keyed by canonical URL, so they only apply when that resource is loaded.
    private static readonly Dictionary<string, string> _nameOverrides = new()
    {
        // hl7.fhir.uv.tools 1.3.0/1.3.1 gives snapshot-behavior the same name as view-hint (RenderingEngineViewHintsCS)
        ["http://hl7.org/fhir/tools/CodeSystem/snapshot-behavior"] = "SnapshotBehaviorCS",
    };

    private record Lit(string System, string Code, string? Display, string? Definition, bool Deprecated);

    public void Export(object untypedOptions, DefinitionCollection dc)
    {
        if (untypedOptions is not FirelyIgTerminologyOptions options)
        {
            throw new ArgumentException("Options must be of type FirelyIgTerminologyOptions");
        }

        string package = $"{dc.MainPackageId}#{dc.MainPackageVersion}";
        string outputDir = options.OutputDirectory;
        Directory.CreateDirectory(outputDir);
        HashSet<string> usedNames = new(StringComparer.OrdinalIgnoreCase);

        bool InMainPackage(DomainResource r) =>
            dc.TryGetPackageSource(r, out string id, out string version) && id == dc.MainPackageId && version == dc.MainPackageVersion;

        foreach (CodeSystem cs in dc.CodeSystemsByUrl.Values.Where(InMainPackage).OrderBy(cs => cs.Url))
        {
            Write(_nameOverrides.TryGetValue(cs.Url, out string? fixedName) ? fixedName : cs.Name ?? cs.Id, cs.Description, cs.ValueSet, cs.Url, Flatten(cs.Url, cs.Concept).ToArray());
        }

        foreach (ValueSet unexpanded in dc.ValueSetsByVersionedUrl.Values.Where(InMainPackage).OrderBy(vs => vs.Url))
        {
            // a VS that is just "all of one CodeSystem in this package" is already covered by that CodeSystem's enum
            if (unexpanded.Compose?.Include is [{ Concept.Count: 0, Filter.Count: 0 } inc] &&
                !inc.ValueSet.Any() && unexpanded.Compose.Exclude.Count == 0 &&
                dc.CodeSystemsByUrl.TryGetValue(inc.System, out CodeSystem? whole) && InMainPackage(whole))
            {
                continue;
            }

            if (!dc.TryExpandVs(unexpanded.Url + "|" + unexpanded.Version, out ValueSet? vs))
            {
                Console.WriteLine($"Skipping {unexpanded.Url}: cannot expand");
                continue;
            }

            Lit[] lits = vs.cgGetFlatConcepts(dc)
                .Where(c => c.IsAbstract != true)
                .Select(c => new Lit(c.System, c.Code, c.Display, c.Definition, c.HasProperty("status", "deprecated")))
                .ToArray();

            string defaultSystem = lits.GroupBy(l => l.System).OrderByDescending(g => g.Count()).FirstOrDefault()?.Key ?? string.Empty;
            Write(vs.Name ?? vs.Id, vs.Description, vs.Url, defaultSystem, lits);
        }

        void Write(string rawName, string? description, string? vsUrl, string defaultSystem, Lit[] lits)
        {
            if (lits.Length == 0)
            {
                return;
            }

            string name = FhirSanitizationUtils.SanitizeForProperty(rawName.Replace(" ", string.Empty).Replace("_", string.Empty), [], FhirNameConventionExtensions.NamingConvention.PascalCase);
            if (!usedNames.Add(name))
            {
                Console.WriteLine($"Skipping duplicate enum name {name} ({vsUrl ?? defaultSystem})");
                return;
            }

            StringBuilder sb = new();
            sb.AppendLine("// <auto-generated/>");
            sb.AppendLine($"// Generated from {package}");
            sb.AppendLine();
            sb.AppendLine("using Hl7.Fhir.Utility;");
            sb.AppendLine();
            sb.AppendLine($"namespace {options.Namespace};");
            sb.AppendLine();
            sb.AppendLine("/// <summary>");
            sb.AppendLine($"/// {Doc(description)}");
            if (vsUrl != null)
            {
                sb.AppendLine($"/// (url: {vsUrl})");
            }

            sb.AppendLine($"/// (system: {defaultSystem})");
            sb.AppendLine("/// </summary>");
            string vsArg = vsUrl == null ? "null" : $"\"{vsUrl}\"";
            sb.AppendLine($"[FhirEnumeration(\"{name}\", {vsArg}, \"{defaultSystem}\")]");
            sb.AppendLine($"public enum {name}");
            sb.AppendLine("{");

            HashSet<string> usedLiterals = new(StringComparer.OrdinalIgnoreCase); // CLS: no case-only differences
            foreach (Lit l in lits)
            {
                string literal = CSharpFirelyCommon.ConvertEnumValue(l.Code);
                for (int i = 2; !usedLiterals.Add(literal); i++)
                {
                    literal = $"{CSharpFirelyCommon.ConvertEnumValue(l.Code)}_{i}";
                }

                sb.AppendLine("  /// <summary>");
                sb.AppendLine($"  /// {Doc(l.Definition, "  ")}");
                sb.AppendLine($"  /// (system: {l.System})");
                if (l.Deprecated)
                {
                    sb.AppendLine("  /// This enum is DEPRECATED.");
                }

                sb.AppendLine("  /// </summary>");
                string system = l.System == defaultSystem ? string.Empty : $", \"{l.System}\"";
                sb.AppendLine($"  [EnumLiteral(\"{FhirSanitizationUtils.SanitizeForValue(l.Code)}\"{system}), Description(\"{FhirSanitizationUtils.SanitizeForValue(l.Display ?? l.Code)}\")]");
                sb.AppendLine($"  {literal},");
            }

            sb.AppendLine("}");
            File.WriteAllText(Path.Combine(outputDir, name + ".cs"), sb.ToString());
        }
    }

    private static string Doc(string? s, string indent = "") => string.IsNullOrEmpty(s)
        ? "MISSING DESCRIPTION"
        : System.Security.SecurityElement.Escape(s).Replace("\r\n", "\n").Replace("\n", "\n" + indent + "/// ");

    private static IEnumerable<Lit> Flatten(string system, IEnumerable<CodeSystem.ConceptDefinitionComponent> concepts)
    {
        foreach (CodeSystem.ConceptDefinitionComponent c in concepts)
        {
            bool isAbstract = c.Property.Any(p => p.Code is "notSelectable" or "abstract" && p.Value is FhirBoolean { Value: true });
            if (!isAbstract)
            {
                bool deprecated = c.Property.Any(p => p.Code == "status" && p.Value is Code { Value: "deprecated" });
                yield return new Lit(system, c.Code, c.Display, c.Definition, deprecated);
            }

            foreach (Lit child in Flatten(system, c.Concept))
            {
                yield return child;
            }
        }
    }
}
