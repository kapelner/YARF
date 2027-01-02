#!/usr/bin/env python3
"""The monthly audit of the algorithms: is there a faster acceptable way to do what the engine does? (.github/workflows/algorithm-audit.yml; the idea is EDI's algorithm audit.)

metadata/algorithms/problems.json lists the problems that the engine solves, with the functions that do it. An agent looks for better ways for each one (metadata/algorithms/AGENT.md). It only reads: nothing is
timed or changed, and a person decides about what it finds (metadata/algorithms/DECISIONS.md).

  check                                   does the list fit the engine? Prints what does not, and fails if there is any
  plan [--problems due|all|ID,ID] [--limit N]    the problems to research now, as JSON. due: those never researched, whose functions changed, or whose result is older than half a year, the longest ago first
  task ID --out task.json                 what the agent of a problem gets
  save ID --dir DIR [--transcript FILE] [--outcome TEXT]   the answer (in the environment variable ANSWER) and the pages that were fetched, or why there is none
  collect --dir DIR --problems ID,ID --body body.md     writes results/ID.json and REPORT.md, and the text of the pull request. Prints how many problems have no answer

Only the standard library is used.
"""
import argparse, datetime, hashlib, json, os, pathlib, re, subprocess, sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
HOME = ROOT / "metadata" / "algorithms"
ENGINE = ROOT / "bindings" / "engine" / "src"
OLD = 183  # days


def problems():
    return json.loads((HOME / "problems.json").read_text(encoding="utf-8"))


def without_comments(text):
    """C++ with comments, strings and characters replaced by blanks, so that places stay the same"""
    def blank(m):
        return re.sub(r"[^\n]", " ", m[0])
    return re.sub(r'//[^\n]*|/\*.*?\*/|"(?:\\.|[^"\\\n])*"|(?<![0-9a-zA-Z_])\'(?:\\.|[^\'\\\n])+\'', blank, text, flags=re.S)


def closing(text, at, pair):
    """The place after the bracket that closes the one at `at`; -1 if none does"""
    depth = 0
    for i in range(at, len(text)):
        if text[i] == pair[0]:
            depth += 1
        elif text[i] == pair[1]:
            depth -= 1
            if depth == 0:
                return i + 1
    return -1


def definitions(text, name):
    """(begin, end) of each definition of the function `name`, in text without comments. A call is followed by no body"""
    found = []
    for m in re.finditer(r"(?<![\w.>])" + re.escape(name) + r"\s*\(", text):
        after = closing(text, m.end() - 1, "()")
        if after < 0:
            continue
        head = re.compile(r"\s*(?:const\b|noexcept\b|override\b|\s)*(?::[^;{}]*)?\{").match(text, after)
        before = re.sub(r"(?:\w+::)+$", "", text[max(0, m.start() - 200):m.start()]).rstrip()  # a name without its class finds it too
        # `if (f(x)) {` ends with a bracket of another, so its text before the name is not a type
        if head and re.search(r"[\w>&*]$", before) and not re.search(r"\b(?:return|else|new|throw|case)$", before):
            end = closing(text, head.end() - 1, "{}")
            if end > 0:
                found.append((m.start(), end))
    return found


def places(problem, engine=ENGINE):
    """{symbol: [(file, line, text)]}"""
    result = {symbol: [] for symbol in problem["symbols"]}
    for name in problem["files"]:
        path = engine / name
        if path.is_file():
            text = without_comments(path.read_text(encoding="utf-8"))
            for symbol in problem["symbols"]:
                for begin, end in definitions(text, symbol):
                    result[symbol].append((name, text.count("\n", 0, begin) + 1, text[begin:end]))
    return result


def code_of(problem, engine=ENGINE):
    """A checksum of the functions, which comments and the layout do not change"""
    parts = [symbol + "".join(re.sub(r"\s+", "", text) for _, _, text in where) for symbol, where in sorted(places(problem, engine).items())]
    return hashlib.sha256("\n".join(parts).encode()).hexdigest()[:16]


def complaints(listed=None, engine=ENGINE):
    listed = listed or problems()
    out, covered, ids = [], set(listed["not_researched"]), set()
    for p in listed["problems"]:
        if not re.fullmatch(r"[a-z0-9-]+", p["id"]) or p["id"] in ids:
            out.append(f"the id {p['id']!r} is there twice or has other characters than a-z, 0-9 and -")
        ids.add(p["id"])
        covered.update(p["files"])
        out += [f"{p['id']}: no function {symbol}() in {', '.join(p['files'])}" for symbol, where in places(p, engine).items() if not where]
    files = {f.name for f in engine.glob("yarf_*.cpp")}
    out += [f"{name}: no such file in the engine" for name in sorted(covered - files)]
    out += [f"{name}: in no problem, and not in not_researched" for name in sorted(files - covered)]
    return out


def last_result(name, home=HOME):
    path = home / "results" / f"{name}.json"
    return json.loads(path.read_text(encoding="utf-8")) if path.is_file() else None


def plan(wanted, limit, today, home=HOME, listed=None, engine=ENGINE):
    listed = (listed or problems())["problems"]
    ids = [p["id"] for p in listed]
    if wanted == "all":
        return ids
    if wanted != "due":
        chosen = [x.strip() for x in wanted.split(",") if x.strip()]
        unknown = [x for x in chosen if x not in ids]
        if unknown or not chosen:
            sys.exit(f"algorithm_audit: no such problem: {', '.join(unknown) or 'none was given'}. There are due, all, and: {', '.join(ids)}")
        return list(dict.fromkeys(chosen))
    due = []
    for p in listed:
        last = last_result(p["id"], home)
        if last is None:
            due.append(("", p["id"]))
        elif last["code"] != code_of(p, engine) or (today - datetime.date.fromisoformat(last["date"])).days > OLD:
            due.append((last["date"], p["id"]))
    due.sort(key=lambda d: d[0])  # stable: those never researched first, in the order of the list
    return [name for _, name in due][:limit]


def problem_called(name):
    for p in problems()["problems"]:
        if p["id"] == name:
            return p
    sys.exit(f"algorithm_audit: no such problem: {name}")


def task(name):
    p = problem_called(name)
    last = last_result(name)
    return {"problem": {k: p[k] for k in ("id", "title", "terms", "software")},
            "functions": [{"function": symbol, "file": f"bindings/engine/src/{file}", "line": line} for symbol, where in places(p).items() for file, line, _ in where],
            "previous": last, "code_changed_since": bool(last) and last["code"] != code_of(p)}


# ---- what the agents did and answered ----

def messages(path):
    """A transcript: a JSON array, or a JSON object on each line"""
    try:
        text = pathlib.Path(path).read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    try:
        data = json.loads(text)
        return data if isinstance(data, list) else [data]
    except ValueError:
        out = []
        for line in text.splitlines():
            try:
                out.append(json.loads(line))
            except ValueError:
                pass
        return out


def everything_in(node):
    if isinstance(node, dict):
        yield node
        node = list(node.values())
    if isinstance(node, list):
        for part in node:
            yield from everything_in(part)


def used(transcript):
    """The pages that were fetched without an error, and the searches"""
    calls, failed = {}, set()
    for part in everything_in(transcript):
        if part.get("type") == "tool_use" and isinstance(part.get("input"), dict):
            calls[part.get("id")] = (part.get("name"), part["input"])
        if part.get("type") == "tool_result" and part.get("is_error"):
            failed.add(part.get("tool_use_id"))
    fetched = [i.get("url", "") for key, (n, i) in calls.items() if n == "WebFetch" and key not in failed]
    return {"fetched": list(dict.fromkeys(fetched)), "searches": [i.get("query", "") for n, i in calls.values() if n == "WebSearch"]}


def why_none(transcript, outcome):
    for m in reversed(transcript):
        if isinstance(m, dict) and m.get("type") == "result" and (m.get("is_error") or m.get("subtype") != "success"):
            return f"the agent ended with an error: {str(m.get('result') or m.get('subtype') or '')[:300]}"
    return f"the agent gave no answer (the step: {outcome or 'unknown'})"


def wrong_with(answer, schema=None):
    """What does not fit the schema, in words; empty if it fits. Only what result.schema.json uses"""
    def look(value, rule, at):
        kinds = {"object": dict, "array": list, "string": str}
        if not isinstance(value, kinds[rule["type"]]):
            return f"{at} is not of the type {rule['type']}"
        if "enum" in rule and value not in rule["enum"]:
            return f"{at} is {value!r}"
        if rule["type"] == "object":
            for key in rule.get("required", []):
                if key not in value:
                    return f"{at} has no {key}"
            for key, inner in rule["properties"].items():
                bad = look(value[key], inner, f"{at}.{key}") if key in value else ""
                if bad:
                    return bad
        if rule["type"] == "array":
            if not rule.get("minItems", 0) <= len(value) <= rule.get("maxItems", 10 ** 6):
                return f"{at} has {len(value)} entries"
            for k, part in enumerate(value):
                bad = look(part, rule["items"], f"{at}[{k}]")
                if bad:
                    return bad
        return ""
    return look(answer, schema or json.loads((HOME / "result.schema.json").read_text(encoding="utf-8")), "the answer")


def same_page(url):
    """The address without what differs between two ways to write it"""
    url = re.sub(r"^https?://(www\.|dx\.)?", "", url.strip()).split("#")[0].rstrip("/").lower()
    return re.sub(r"^arxiv\.org/(?:abs|pdf|html)/([0-9.]+?)(?:v[0-9]+)?(?:\.pdf)?$", r"arxiv.org/\1", url)


def plain(text, most=1500):
    """Words of an agent, who has read the web, for a page on GitHub: one line that can neither notify people nor bring in links, pictures or HTML"""
    text = re.sub(r"\s+", " ", str(text)).strip()
    text = text if len(text) <= most else text[:most].rstrip() + " ..."
    text = re.sub(r"https?://", "", text)
    text = re.sub(r"([\\`*_\[\]|#~])", r"\\\1", text)
    return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("@", "@\u200b")


def is_own_file(source):
    """A file of this repository is a source too: the agents read the code"""
    name = re.sub(r":[0-9,-]+$", "", source)
    return bool(re.fullmatch(r"[\w/.-]+", name)) and ".." not in name and not name.startswith("/") and (ROOT / name).is_file()


def link(url):
    if is_own_file(url):
        return f"`{url}`"
    return f"<{url}>" if re.fullmatch(r"https?://[^\s<>\"'`|\\]{1,500}", url) else plain(url, 300)


def with_ids(answer, last, name, today):
    """Each finding gets the id of the earlier one that it repeats, or a new one"""
    old = {f["id"] for f in (last or {}).get("findings", [])}
    taken, k = set(), 0
    for f in answer["findings"]:
        if f["same_as"] in old and f["same_as"] not in taken:
            f["id"] = f["same_as"]
        else:
            k += 1
            while f"{name}.{today}.{k}" in old | taken:
                k += 1
            f["id"] = f"{name}.{today}.{k}"
        taken.add(f["id"])
        f["new"] = f["id"] not in old
    return answer


def details(f):
    lines = [f"- **{plain(f['title'], 200)}** (`{f['id']}`{', new' if f['new'] else ''}): {plain(f['what'])}",
             f"  - {f['kind']}; changes results: **{f['changes_results']}**; confidence: {f['confidence']}; license: {plain(f['license'], 200)}",
             f"  - Claimed: {plain(f['claimed_gain'])}", f"  - Drawbacks: {plain(f['drawbacks'])}", f"  - Sources: {', '.join(link(u) for u in f['sources'])}"]
    if f["not_fetched"]:
        lines.append(f"  - **Not fetched by the agent, so not to be trusted:** {', '.join(link(u) for u in f['not_fetched'])}")
    return lines


def report(home=HOME, listed=None):
    listed = (listed or problems())["problems"]
    rows, parts = [], []
    for p in listed:
        last = last_result(p["id"], home)
        if last is None:
            rows.append(f"| {p['title']} (`{p['id']}`) | never | | |")
            continue
        rows.append(f"| {p['title']} (`{p['id']}`) | {last['date']} | {last['conclusion'].replace('_', ' ')} | {len(last['findings'])} |")
        parts += ["", f"## {p['title']}", "", f"`{p['id']}`, {last['date']}, on commit {last['commit'][:7]}. Now: {plain(last['now'])}", "", plain(last["summary"])]
        if last["findings"]:
            parts += [""] + [line for f in last["findings"] for line in details(f)]
    return "\n".join(["# The algorithms of the engine, and what may be faster", "",
                      "Written by `scripts/algorithm_audit.py`: do not edit it. These are proposals of agents that read papers and the code. **Nothing here was tried or timed**, and a gain is what its source claims.",
                      "What was decided is in `DECISIONS.md`.", "", "| Problem | Researched | Conclusion | Findings |", "|---|---|---|---|", *rows, *parts]) + "\n"


def collect(folder, names, today, commit, home=HOME, listed=None, engine=ENGINE):
    """Writes the results and the report. Returns the text of the pull request and {problem: why it has no answer}"""
    listed = listed or problems()
    schema = json.loads((HOME / "result.schema.json").read_text(encoding="utf-8"))
    none, done = {}, []
    for name in names:
        path = folder / f"{name}.json"
        saved = json.loads(path.read_text(encoding="utf-8")) if path.is_file() else {"why": "its job did not finish"}
        bad = saved.get("why") or wrong_with(saved["answer"], schema)
        if bad:
            none[name] = bad
            continue
        last = last_result(name, home)
        answer = with_ids(saved["answer"], last, name, today.isoformat())
        fetched = {same_page(u) for u in saved["fetched"]}
        for f in answer["findings"]:
            f["not_fetched"] = [u for u in f["sources"] if same_page(u) not in fetched and not is_own_file(u)]
        p = next(p for p in listed["problems"] if p["id"] == name)
        result = {"problem": name, "date": today.isoformat(), "commit": commit, "code": code_of(p, engine), **{k: answer[k] for k in ("now", "conclusion", "summary", "findings")},
                  "searches": saved["searches"], "fetched": saved["fetched"]}
        (home / "results").mkdir(parents=True, exist_ok=True)
        (home / "results" / f"{name}.json").write_text(json.dumps(result, indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
        done.append((p, result))
    if done:
        (home / "REPORT.md").write_text(report(home, listed), encoding="utf-8")
    body = [f"{len(done)} of {len(names)} problems were researched. **Nothing was tried or timed**: a gain is what its source claims.", "",
            "Before merging, enter what you decide into `metadata/algorithms/DECISIONS.md`, with the ids, so that it is not proposed again. Merging keeps the results only; it changes no code."]
    for p, result in done:
        if result["findings"]:
            body += ["", f"### {p['title']}", ""] + [line for f in result["findings"] for line in details(f)]
    nothing = [p["title"] for p, result in done if not result["findings"]]
    if nothing:
        body += ["", "### Nothing to propose", "", *[f"- {title}" for title in nothing]]
    if none:
        body += ["", "### Not researched: these are not clean, only unknown", "", *[f"- `{name}`: {plain(why, 400)}" for name, why in none.items()]]
    wrong = complaints(listed, engine)
    if wrong:
        body += ["", "### The list of problems does not fit the engine any more", "", "Please repair `metadata/algorithms/problems.json`:", "", *[f"- {plain(w)}" for w in wrong]]
    text = "\n".join(body) + "\n"
    if len(text) > 60000:  # GitHub takes 65,536 characters
        text = text[:60000].rsplit("\n", 1)[0] + "\n\nThe rest is in `metadata/algorithms/REPORT.md`.\n"
    return text, none


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("check")
    c = commands.add_parser("plan")
    c.add_argument("--problems", default="due")
    c.add_argument("--limit", type=int, default=8)
    c = commands.add_parser("task")
    c.add_argument("id")
    c.add_argument("--out", required=True)
    c = commands.add_parser("save")
    c.add_argument("id")
    c.add_argument("--dir", required=True, type=pathlib.Path)
    c.add_argument("--transcript", default="")
    c.add_argument("--outcome", default="")
    c = commands.add_parser("collect")
    c.add_argument("--dir", required=True, type=pathlib.Path)
    c.add_argument("--problems", required=True)
    c.add_argument("--body", required=True)
    a = parser.parse_args()
    today = datetime.datetime.now(datetime.timezone.utc).date()
    if a.command == "check":
        wrong = complaints()
        print("\n".join(wrong) or f"algorithm_audit: ok, {len(problems()['problems'])} problems")
        sys.exit(1 if wrong else 0)
    if a.command == "plan":
        print(json.dumps(plan(a.problems, a.limit, today)))
    if a.command == "task":
        pathlib.Path(a.out).write_text(json.dumps(task(a.id), indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
    if a.command == "save":
        problem_called(a.id)
        transcript = messages(a.transcript) if a.transcript else []
        try:
            saved = {"answer": json.loads(os.environ.get("ANSWER", "")), **used(transcript)}
        except ValueError:
            saved = {"why": why_none(transcript, a.outcome)}
        a.dir.mkdir(parents=True, exist_ok=True)
        (a.dir / f"{a.id}.json").write_text(json.dumps(saved, ensure_ascii=False), encoding="utf-8")
    if a.command == "collect":
        commit = subprocess.run(["git", "rev-parse", "HEAD"], capture_output=True, text=True, check=True, cwd=ROOT).stdout.strip()
        names = [x for x in a.problems.split(",") if x]
        for name in names:
            problem_called(name)
        body, none = collect(a.dir, names, today, commit)
        pathlib.Path(a.body).write_text(body, encoding="utf-8")
        print(len(none))


if __name__ == "__main__":
    main()
