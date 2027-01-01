#!/usr/bin/env python3
"""One master for each vignette of all languages: bindings/vignette/vignette.src.md for the main one, and custom_functions.src.md for the one that sets each
custom function against the default. Each language's vignettes are made from them.

    python3 scripts/vignette/vignette_source.py assemble [LANG...]   write the input of each language's builder from the master (default: all that have code)
    python3 scripts/vignette/vignette_source.py check                fail if one is not what the master gives, if a feature is not in the vignette, or if
                                                                     the C++ and JavaScript of an example do not have the same functions
    python3 scripts/vignette/vignette_source.py todo LANG            the parts that have no code for a language yet

Then the builder of the language runs the code and writes the vignettes with their outputs: scripts/vignette/build_r_vignette.R for R. The idea and the
markup are those of bartMachine's scripts/vignette/vignette_source.py. The master is Markdown with

    <!-- only r python -->  ...  <!-- end only -->   lines for these languages alone: code blocks, or prose about one language
    {{r python: text}}                              the same inside a paragraph
    {{name}}                                        the spelling of a name of the API: vignette_names.json. {{lang}} is the name of the language
    <!-- part NAME -->                              what follows can be run by itself, in a session of its own, up to the next part
    <!-- custom NAME... -->                         the custom functions in custom/NAME.cpp and custom/NAME.js, which are the same for all languages
    <!-- script NAME... -->                         the custom functions in custom_functions/NAME.cpp. For R, a chunk that puts them into the variable NAME
    <!-- data NAME... -->                           R only: writes these objects to data/, for the languages that cannot draw R's random numbers
    <!-- figure NAME TEXT -->                       the picture NAME that the code above has drawn into a file, with its description

{{...}} is read in prose only, never in code blocks."""
import difflib
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
FOLDER = ROOT / "bindings" / "vignette"
SOURCE = FOLDER / "vignette.src.md"
CUSTOM = FOLDER / "custom"
COMPARED = FOLDER / "custom_functions"
# vignette: its master. The first is the main one, whose files LANGUAGES has. Those of the others are next to them, under this name.
VIGNETTES = {"YARF": SOURCE, "custom-functions": FOLDER / "custom_functions.src.md"}
# language: (its name, the input of its builder, relative to the root). A language takes part once it is in vignette_names.json.
LANGUAGES = {
    "r": ("R", "R/vignettes/YARF.Rmd.orig"),
    "python": ("Python", "python/docs/vignette.src.md"),
    "julia": ("Julia", "julia/docs/vignette.src.md"),
    "javascript": ("JavaScript", "javascript/docs/vignette.src.md"),
    "java": ("Java", "java/docs/vignette.src.md"),
    "csharp": ("C#", "csharp/docs/vignette.src.md"),
    "go": ("Go", "go/docs/vignette.src.md"),
    "rust": ("Rust", "rust/docs/vignette.src.md"),
    "php": ("PHP", "php/docs/vignette.src.md"),
    "erlang": ("Erlang", "erlang/guides/vignette.src.md"),
    "ruby": ("Ruby", "ruby/guide/vignette.src.md"),
    "swift": ("Swift", "swift/docs/vignette.src.md"),
    "matlab": ("MATLAB", "matlab/doc/vignette.src.md"),
    "stata": ("Stata", "stata/docs/vignette.src.md"),
}
NAMES = json.loads((FOLDER / "vignette_names.json").read_text(encoding="utf-8"))
HEADER = "<!-- Made from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit that file, not this one. -->"
ONLY = re.compile(r"^<!-- only ([a-z ]+) -->$")
DIRECTIVE = re.compile(r"^<!-- (custom|script|data|figure) (.+) -->$")
CUSTOM_FILES = sorted([*CUSTOM.glob("*.cpp"), *CUSTOM.glob("*.js")])
SPAN = re.compile(r"\{\{([a-z]+(?: [a-z]+)*): ?(.*?)\}\}")
VAR = re.compile(r"\{\{(\w+)\}\}")


def output_of(lang, vignette):
    """The input of the language's builder for a vignette."""
    path = ROOT / LANGUAGES[lang][1]
    return path if vignette == "YARF" else path.with_name(vignette + path.name[path.name.index("."):])


def languages_of(text, where):
    names = text.split()
    unknown = [n for n in names if n not in LANGUAGES]
    if unknown:
        sys.exit(f"{SOURCE}:{where}: unknown language {' '.join(unknown)}")
    return names


def prose(line, lang, where):
    line = SPAN.sub(lambda m: m[2] if lang in languages_of(m[1], where) else "", line)

    def name(m):
        if m[1] == "lang":
            return LANGUAGES[lang][0]
        if m[1] not in NAMES[lang]:
            sys.exit(f"{SOURCE}:{where}: vignette_names.json has no {m[1]} for {lang}")
        return NAMES[lang][m[1]]
    return VAR.sub(name, line)


def custom(name):
    """The two files of a custom function as code blocks, each under its name."""
    out = []
    for extension, fence in (("cpp", "cpp"), ("js", "js")):
        file = CUSTOM / f"{name}.{extension}"
        out += [f"`{file.name}`:", "", f"```{fence}", *file.read_text(encoding="utf-8").rstrip().split("\n"), "```", ""]
    return out[:-1]


def script(name, lang):
    """A file of custom_functions/: code of R that can be pasted as it is, or the file under its name."""
    code = (COMPARED / f"{name}.cpp").read_text(encoding="utf-8").rstrip().split("\n")
    if lang == "r":
        return ["```{r}", f'{name} = r"(', *code, ')"', "```", ""]
    return [f"`{name}.cpp`:", "", "```cpp", *code, "```", ""]


def directive(kind, text, lang):
    if kind == "script":
        return [line for name in text.split() for line in script(name, lang)][:-1]
    if kind == "custom":
        blocks = []
        for name in text.split():
            blocks += custom(name) + [""]
        return blocks[:-1]
    if kind == "data":
        if lang != "r":
            return []
        return ["", "```{r, include=FALSE}", "export_data(%s)" % ", ".join(text.split()), "```"]
    name, alt = text.split(" ", 1)
    return ["", f"![{alt}](figures/{name}.png)"]


def assemble(lang, vignette="YARF"):
    source = VIGNETTES[vignette]
    header = HEADER.replace(SOURCE.name, source.name)
    out, shown, in_code, only = [], True, False, None
    for where, line in enumerate(source.read_text(encoding="utf-8").rstrip().split("\n"), 1):
        if line.startswith("```"):
            in_code = not in_code
        elif not in_code:
            m = ONLY.match(line)
            if m:
                if only is not None:
                    sys.exit(f"{source}:{where}: the region of line {only} has no end")
                only, shown = where, lang in languages_of(m[1], where)
                continue
            if line == "<!-- end only -->":
                if only is None:
                    sys.exit(f"{source}:{where}: this ends no region")
                only, shown = None, True
                continue
            m = DIRECTIVE.match(line)
            if m and shown:
                out += directive(m[1], m[2], lang)
                continue
            if shown:
                empty = not line
                line = prose(line, lang, where)
                if not line and not empty:
                    continue
        if shown:
            out.append(line)
    if in_code or only is not None:
        sys.exit(f"{source}: a code block or region has no end")
    text = re.sub(r"\n{3,}", "\n\n", "\n".join(out)).strip() + "\n"
    if text.startswith("---\n"):  # the header must come after the YAML
        end = text.index("\n---\n", 4) + 5
        return text[:end] + "\n" + header + "\n" + text[end:]
    return header + "\n\n" + text


def functions_in(path):
    """The names of the functions that a file defines and YARF calls."""
    known = set(re.findall(r"`(\w+)`", table_of_steps()))
    return {f for f in known if re.search(rf"\b{f}\(", path.read_text(encoding="utf-8"))}


def table_of_steps():
    text = SOURCE.read_text(encoding="utf-8")
    return text[text.index("| Step | Argument |"):text.index("Code that several of your functions need")]


def older_than_master(name, vignette):
    """The first line of the assembled vignette that the built one of R does not have."""
    built = ROOT / "R" / "vignettes" / f"{name}.Rmd"
    built_text = built.read_text(encoding="utf-8") if built.exists() else ""
    in_code = hidden = False
    for line in vignette.split("\n"):
        if line.startswith("```"):
            in_code, hidden = not in_code, "include=FALSE" in line or "echo=FALSE" in line
        elif not (in_code and hidden) and line and not line.startswith("<!--") and line not in built_text:
            return [f"R/vignettes/{name}.Rmd is older than the master: run scripts/vignette/build_r_vignette.R. Missing: {line[:80]}"]
    return []


def choices_of_predict():
    """The values of `type` and `interval` that predict() for a YARF model accepts, without the defaults: {"type": [...], "interval": [...]}. They are in the
    code that checks them, for all languages. An argument whose values cannot be read has none here."""
    code = (ROOT / "bindings" / "cpp" / "yarf_api_predict.cpp").read_text(encoding="utf-8")
    body = re.search(r"^Value Model::predict\(const Arguments&.*?^\}", code, re.M | re.S)
    out = {}
    for argument in ("type", "interval"):
        m = re.search(rf'read\.choice\(\s*"{argument}",\s*"(\w+)",\s*\{{([^}}]*)\}}', body[0]) if body else None
        out[argument] = [value for value in re.findall(r'"(\w+)"', m[2]) if value != m[1]] if m else []
    return out


def check():
    problems = []
    for lang in NAMES:
        for name in VIGNETTES:
            path = output_of(lang, name)
            now, wanted = (path.read_text(encoding="utf-8") if path.exists() else ""), assemble(lang, name)
            if now != wanted:
                diff = list(difflib.unified_diff(now.split("\n"), wanted.split("\n"), str(path.relative_to(ROOT)), "from the master", lineterm=""))
                problems += [f"{path.relative_to(ROOT)} is not what the master gives: edit the master, then run assemble and the builder", *diff[:20]]
    # every function of the package, and every argument that takes a custom function, is in R's vignette
    vignette = assemble("r")
    exports = re.findall(r"^export\((\w+)\)", (ROOT / "R" / "NAMESPACE").read_text(encoding="utf-8"), re.M)
    left_out = {"shared_initial_substring"}  # a helper that is not about forests
    problems += [f"the vignette does not mention {f}()" for f in exports if f not in left_out and not re.search(rf"\b{f}\(", vignette)]
    scripts = {s for file in (ROOT / "R" / "man").glob("*.Rd") for s in re.findall(r"\\item\{(\w+_scripts?)\}", file.read_text(encoding="utf-8"))}
    problems += [f"the vignette does not mention {s}" for s in sorted(scripts) if s not in vignette]
    # so is every other argument of YARF(), as code: a word of the prose, such as "honest", does not count
    usage = (ROOT / "R" / "man" / "YARF.Rd").read_text(encoding="utf-8")
    usage = usage[usage.index("\\usage{"):usage.index("\\arguments{")]
    arguments = re.findall(r"^  (\w+)(?: =|,|$)", usage, re.M)
    if "num_trees" not in arguments:
        problems.append("cannot read the arguments of YARF() in R/man/YARF.Rd")
    ignored = {"debug_log"}  # has no effect any more
    problems += [f"the vignette does not mention the argument {a} of YARF()" for a in arguments
                 if a not in ignored and not re.search(rf"\b{a} = |`{a}`|\({a},", vignette)]
    # so is every kind of prediction and of interval, in this form: words such as "local" and "oob" are values of other arguments too
    for argument, values in choices_of_predict().items():
        if not values:
            problems.append(f"cannot read the values of '{argument}' of predict() in bindings/cpp/yarf_api_predict.cpp")
        problems += [f'the vignette does not mention {argument} = "{value}" of predict()' for value in values
                     if not re.search(rf'\b{argument} = "{value}"', vignette)]
    # every step has an example, in both languages
    shown = {name for line in re.findall(r"^<!-- custom (.+) -->$", SOURCE.read_text(encoding="utf-8"), re.M) for name in line.split()}
    stems = {file.stem for file in CUSTOM_FILES}
    problems += [f"custom/{name} is not in the vignette" for name in sorted(stems - shown)]
    covered = set()
    for name in sorted(shown):
        in_cpp, in_js = functions_in(CUSTOM / f"{name}.cpp"), functions_in(CUSTOM / f"{name}.js")
        covered |= in_cpp & in_js
        if in_cpp != in_js:
            problems.append(f"custom/{name}: only in one language: {' '.join(sorted(in_cpp ^ in_js))}")
    steps = {f for f in re.findall(r"`(\w+)`", table_of_steps()) if not f.endswith("_script")}
    problems += [f"no example of {f}() in both languages" for f in sorted(steps - covered)]
    # every step is compared with the default in the other vignette
    compared = assemble("r", "custom-functions")
    shown = {name for line in re.findall(r"^<!-- script (.+) -->$", VIGNETTES["custom-functions"].read_text(encoding="utf-8"), re.M) for name in line.split()}
    files = {file.stem: file for file in COMPARED.glob("*.cpp")}
    problems += [f"custom_functions/{name}.cpp is not in the vignette" for name in sorted(set(files) - shown)]
    done = {f for name in shown & set(files) for f in functions_in(files[name])}
    problems += [f"no comparison of {f}() with the default" for f in sorted(steps - done)]
    problems += [f"the vignette of the comparisons does not mention {s}" for s in sorted(scripts) if s not in compared]
    # the built vignettes of R have the text and code of the masters
    for name in VIGNETTES:
        problems += older_than_master(name, assemble("r", name))
    built = ROOT / "R" / "vignettes" / "YARF.Rmd"
    built_text = built.read_text(encoding="utf-8") if built.exists() else ""
    for file in CUSTOM_FILES:
        if file.read_text(encoding="utf-8").rstrip() not in built_text:
            problems.append(f"R/vignettes/YARF.Rmd is older than custom/{file.name}: run scripts/vignette/build_r_vignette.R")
    print("\n".join(problems) or "vignette_source: ok")
    return 1 if problems else 0


def todo(lang):
    part, has_r, has_lang = "introduction", False, False
    for line in [*SOURCE.read_text(encoding="utf-8").split("\n"), "<!-- part end -->"]:
        m = ONLY.match(line)
        if m:
            has_r, has_lang = has_r or "r" in m[1].split(), has_lang or lang in m[1].split()
        m = re.match(r"^<!-- part (\w+) -->$", line)
        if m:
            if has_r and not has_lang:
                print(part)
            part, has_r, has_lang = m[1], False, False
    missing = sorted(set(NAMES["r"]) - set(NAMES.get(lang, {})))
    if missing:
        print("names:", " ".join(missing))


def main():
    command, arguments = (sys.argv[1] if len(sys.argv) > 1 else ""), sys.argv[2:]
    if command == "check":
        sys.exit(check())
    if command not in ("assemble", "todo") or any(a not in LANGUAGES for a in arguments) or (command == "todo" and len(arguments) != 1):
        sys.exit(__doc__)
    if command == "todo":
        return todo(arguments[0])
    for lang in arguments or NAMES:
        if lang not in NAMES:
            sys.exit(f"{lang} has no names in vignette_names.json yet")
        for name in VIGNETTES:
            path = output_of(lang, name)
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(assemble(lang, name), encoding="utf-8")
            print("wrote", path.relative_to(ROOT))


if __name__ == "__main__":
    main()
