// Checks .docx files against Microsoft's Open XML SDK validator (the schemas plus the SDK's semantic rules).
//   DocxValidate FILE...            list every error in each file
//   DocxValidate --diff BASE EDITED list the errors EDITED has that BASE does not (by part and message), exit 1 if any
// A passing file is evidence, not proof, that Word opens it: Word's own repair rules are not all in the schemas.
using DocumentFormat.OpenXml;
using DocumentFormat.OpenXml.Packaging;
using DocumentFormat.OpenXml.Validation;

static List<(string Part, string Message)> Check(string path)
{
    using var doc = WordprocessingDocument.Open(path, false);
    var validator = new OpenXmlValidator(FileFormatVersions.Microsoft365);
    return validator.Validate(doc)
        .Select(e => (e.Part?.Uri.ToString() ?? "(package)", e.Description))
        .ToList();
}

if (args.Length == 3 && args[0] == "--diff")
{
    var baseline = Check(args[1]).GroupBy(e => e).ToDictionary(g => g.Key, g => g.Count());
    var added = new List<string>();
    foreach (var g in Check(args[2]).GroupBy(e => e))
    {
        baseline.TryGetValue(g.Key, out var had);
        if (g.Count() > had) added.Add($"{g.Key.Part}\t{g.Key.Message} (x{g.Count() - had} new)");
    }
    foreach (var line in added) Console.WriteLine(line);
    return added.Count == 0 ? 0 : 1;
}
if (args.Length == 0) { Console.Error.WriteLine("usage: DocxValidate FILE... | --diff BASE EDITED"); return 2; }
var failed = false;
foreach (var f in args)
{
    var errors = Check(f);
    Console.WriteLine($"{f}: {errors.Count} error(s)");
    foreach (var (part, msg) in errors) Console.WriteLine($"  {part}\t{msg}");
    failed |= errors.Count > 0;
}
return failed ? 1 : 0;
