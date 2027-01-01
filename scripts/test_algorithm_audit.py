#!/usr/bin/env python3
"""Tests of scripts/algorithm_audit.py, without the network: python3 scripts/test_algorithm_audit.py"""
import copy, datetime, json, pathlib, sys, tempfile, unittest

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
import algorithm_audit as audit

CODE = '''
// fast(int x) { in a comment }
int slow(int x) { const char* s = "fast(1) {"; return x; }
double Forest::fast(const std::vector<int>& x, int y) const {
  if (slow(y)) { return 1; }  // a remark
  return 0;
}
int user() { if (fast(x, 1)) { return fast(x, 2); } return 0; }
'''
LISTED = {"problems": [{"id": "one", "title": "One", "files": ["yarf_a.cpp"], "symbols": ["fast"], "terms": [], "software": []},
                       {"id": "two", "title": "Two", "files": ["yarf_a.cpp"], "symbols": ["slow"], "terms": [], "software": []}], "not_researched": {}}
DAY = datetime.date(2027, 1, 14)
FINDING = {"title": "A better way", "kind": "speed", "what": "w", "claimed_gain": "2 times", "changes_results": "no", "license": "from a paper", "drawbacks": "none", "confidence": "low",
           "sources": ["https://arxiv.org/abs/1234.5678"], "same_as": ""}
ANSWER = {"now": "O(n)", "conclusion": "candidates_found", "summary": "s", "findings": [FINDING], "searched": ["a"]}


class Tests(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.folder = pathlib.Path(folder.name)
        self.engine, self.home, self.answers = (self.folder / x for x in ("engine", "home", "answers"))
        for f in (self.engine, self.home, self.answers):
            f.mkdir()
        self.write(CODE)

    def write(self, code):
        (self.engine / "yarf_a.cpp").write_text(code, encoding="utf-8")

    def collect(self, answers, names=("one",), day=DAY):
        for f in self.answers.iterdir():
            f.unlink()
        for name, saved in answers.items():
            (self.answers / f"{name}.json").write_text(json.dumps(saved), encoding="utf-8")
        return audit.collect(self.answers, list(names), day, "c" * 40, self.home, LISTED, self.engine)

    def saved(self, fetched=("https://arxiv.org/pdf/1234.5678v2",), **change):
        answer = copy.deepcopy(ANSWER)
        answer.update(change)
        return {"answer": answer, "fetched": list(fetched), "searches": ["q"]}

    def test_the_list_fits_the_engine(self):
        # the workflow reports what does not fit in the pull request, as another change should not fail over it
        self.assertEqual([c for c in audit.complaints() if "the id " in c], [])

    def test_definitions_are_told_from_calls_comments_and_strings(self):
        where = audit.places(LISTED["problems"][0], self.engine)["fast"]
        self.assertEqual([line for _, line, _ in where], [4])
        self.assertTrue(where[0][2].rstrip().endswith("}"))

    def test_what_does_not_fit_is_told(self):
        listed = copy.deepcopy(LISTED)
        listed["problems"][0]["symbols"].append("gone")
        (self.engine / "yarf_b.cpp").write_text("", encoding="utf-8")
        self.assertEqual(audit.complaints(listed, self.engine), ["one: no function gone() in yarf_a.cpp", "yarf_b.cpp: in no problem, and not in not_researched"])

    def test_due_are_new_changed_and_old_problems(self):
        plan = lambda day=DAY, limit=8, wanted="due": audit.plan(wanted, limit, day, self.home, LISTED, self.engine)
        self.assertEqual(plan(), ["one", "two"])
        self.assertEqual(plan(limit=1), ["one"])
        self.collect({"one": self.saved()})
        self.assertEqual(plan(), ["two"])
        self.write(CODE.replace("a remark", "another remark").replace("return 0;\n}", "return  0;\n}"))
        self.assertEqual(plan(), ["two"])  # neither comments nor the layout count
        self.write(CODE.replace("return 1;", "return 2;"))
        self.assertEqual(plan(), ["two", "one"])
        self.write(CODE)
        self.assertEqual(plan(day=DAY + datetime.timedelta(days=200)), ["two", "one"])
        self.assertEqual(plan(wanted="all"), ["one", "two"])
        self.assertEqual(plan(wanted="two, two"), ["two"])
        for wrong in ("three", ",", "one;ls"):
            with self.assertRaises(SystemExit):
                plan(wanted=wrong)

    def test_a_problem_without_an_answer_is_never_clean(self):
        body, none = self.collect({"one": {"why": "the agent ended with an error: limit"}}, ("one", "two"))
        self.assertEqual(none, {"one": "the agent ended with an error: limit", "two": "its job did not finish"})
        self.assertIn("0 of 2 problems were researched", body)
        self.assertIn("Not researched", body)
        self.assertFalse((self.home / "REPORT.md").exists())

    def test_answers_that_do_not_fit_are_not_taken(self):
        for change, word in (({"conclusion": "fine"}, "conclusion"), ({"findings": [dict(FINDING, sources=[])]}, "entries"), ({"findings": [FINDING] * 6}, "entries"),
                             ({"summary": 3}, "string")):
            _, none = self.collect({"one": self.saved(**change)})
            self.assertIn(word, none["one"])
        self.assertIsNone(audit.last_result("one", self.home))

    def test_more_than_was_asked_for_does_no_harm(self):
        _, none = self.collect({"one": self.saved(problem="one: in other words, as the agents of the first run had it")})
        self.assertEqual(none, {})
        self.assertEqual(audit.last_result("one", self.home)["problem"], "one")

    def test_sources_that_were_not_fetched_are_marked(self):
        body, _ = self.collect({"one": self.saved()})
        self.assertNotIn("Not fetched", body)  # /abs/ and /pdf/ are the same paper
        body, _ = self.collect({"one": self.saved(fetched=["https://arxiv.org/abs/9999.0001"])})
        self.assertIn("Not fetched by the agent", body)

    def test_files_of_the_repository_are_sources(self):
        own = "bindings/engine/src/yarf_shap.cpp"
        body, _ = self.collect({"one": self.saved(findings=[dict(FINDING, sources=[own, own + ":120"])])})
        self.assertNotIn("Not fetched", body)
        for other in ("bindings/engine/src/yarf_none.cpp", "../secret", "/etc/passwd"):
            body, _ = self.collect({"one": self.saved(findings=[dict(FINDING, sources=[other])])})
            self.assertIn("Not fetched", body)

    def test_findings_keep_their_ids(self):
        self.collect({"one": self.saved()})
        first = audit.last_result("one", self.home)["findings"][0]
        self.assertEqual((first["id"], first["new"]), ("one.2027-01-14.1", True))
        again = [dict(FINDING, same_as=first["id"]), dict(FINDING, same_as=first["id"]), dict(FINDING, same_as="made up")]
        self.collect({"one": self.saved(findings=again)})
        found = audit.last_result("one", self.home)["findings"]
        self.assertEqual([(f["id"], f["new"]) for f in found], [("one.2027-01-14.1", False), ("one.2027-01-14.2", True), ("one.2027-01-14.3", True)])

    def test_words_of_agents_cannot_do_anything_on_github(self):
        text = audit.plain("@kapelner ![x](https://evil.example/a.png) <img src=x> | a\n# b")
        self.assertNotIn("@kapelner", text)
        self.assertNotIn("![", text)
        self.assertNotIn("https://", text)
        self.assertNotIn("<", text)
        self.assertNotIn("\n", text)
        self.assertEqual(audit.link("https://arxiv.org/abs/1"), "<https://arxiv.org/abs/1>")
        self.assertNotIn("<", audit.link("javascript:alert(1)>"))

    def test_the_text_fits_on_github(self):
        long = dict(FINDING, what="x" * 5000, drawbacks="y" * 5000)
        body, _ = self.collect({"one": self.saved(findings=[long] * 5)})
        self.assertLess(len(body), 65000)

    def test_a_transcript_tells_what_was_fetched(self):
        call = lambda key, name, **given: {"type": "assistant", "message": {"content": [{"type": "tool_use", "id": key, "name": name, "input": given}]}}
        transcript = [call("1", "WebFetch", url="https://a.org"), call("2", "WebFetch", url="https://b.org"), call("3", "WebSearch", query="q"),
                      {"type": "user", "message": {"content": [{"type": "tool_result", "tool_use_id": "2", "is_error": True}]}}, {"type": "result", "subtype": "error_max_turns", "is_error": True}]
        for text in (json.dumps(transcript), "\n".join(json.dumps(m) for m in transcript)):
            path = self.folder / "transcript"
            path.write_text(text, encoding="utf-8")
            self.assertEqual(audit.used(audit.messages(path)), {"fetched": ["https://a.org"], "searches": ["q"]})
            self.assertIn("error_max_turns", audit.why_none(audit.messages(path), "failure"))
        self.assertIn("failure", audit.why_none(audit.messages("/none"), "failure"))


if __name__ == "__main__":
    unittest.main()
