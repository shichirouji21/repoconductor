"""Typed native build evidence, retained separately from the four release files.

Only the hosted maps' displayed literal bodies may be replaced by individual
lengths and hashes. The job compares against the original. Raw logs, test
programs and PTY streams stay private.
"""

import hashlib
import json
from pathlib import Path
import re
import sys

import archives
import build_history
import gmp
from gmp import need
import identity
import intent
import targets

MAC = "macos-arm64"
NEGATIVES = {
    "tar traversal": "unsafe archive path",
    "forged checksum": "SHA-256 mismatch", "corrupt archive": "truncated",
    "missing dashboard": "missing or empty executable", "missing Git helper": "runtime inventory",
    "right version, wrong program": "runtime inventory", "wrong CPU": "program header",
    "linked helper": "regular file", "wrong helper mode": "runtime inventory",
    "compiler licence for bytestring": "incorrect release material haskell/bytestring/LICENSE",
    "removed source": "missing or extra source", "missing relink implementation": "missing or extra source",
    "changed source": "incorrect release material source/archives/git-2.56.1.tar.xz",
    "damaged installation instructions": "incorrect release material REBUILD.md",
    "lost native credit": "incorrect release material native/git/ATTRIBUTIONS.txt",
    "missing RTS xxHash": "missing or extra source",
    "changed SSH licence": "incorrect release material native/openssh/LICENCE",
    "wrong component version": "terms or classification", "wrong terms": "terms or classification",
    "false exclusion": "terms or classification", "joint generator omission": "terms or classification",
    "joint missing explicit credit": "missing credit", "changed source pin": "source digest",
}
CASES = ("fallback", "missing", "no-symbols", "normal", "changed", "relinked")
MAX_JSON = 192 << 20


def root_path(target):
    need(type(target) is str and target in targets.TARGETS, "unsupported native job")
    return (Path("/private/tmp") if target == MAC else Path("/tmp")) / ("repoconductor-build-" + target)


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def index(row, key, blobs):
    need(key in identity.CHECKS and type(blobs) is dict and blobs, "wrong proof group")
    identity._number(row["job_id"], "job ID")
    identity.validate_run(row["run"])
    for name, value in blobs.items():
        need(re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9._-]{0,110}",name)
             and type(value) is bytes and 0 < len(value) <= MAX_JSON, "invalid proof file")
    return dict(schema=1, check=key, job=row["job_id"], run=row["run"], target=row["target"],
                inventory=intent.digest(row["files"]), asset=row["asset"], archive=row["sha256"],
                size=row["size"], members={k:dict(size=len(v),sha256=_sha(v)) for k,v in blobs.items()})


def verify_index(row, key, blobs, supplied):
    need(identity.encode(index(row,key,blobs)) == identity.encode(supplied), "changed native proof or scope")


def check_binding(row,key,data,expected):
    need(_sha(data) == expected, "proof disagrees with bound check")
    document = identity.decode(data)
    need(document.get("run") == row["run"] and document.get("job") == row["job_id"]
         and document.get("check") == key, "wrong original proof owner")


def guard(value, target):
    """Additional disclosure check after enforcing a member-specific schema."""
    prefix = str(root_path(target))
    suspect = re.compile(r"(?:[\x00-\x1f\x7f]|(?:^|/)\.\.(?:/|$)|://|::(?:error|warning|set-|add-)|"
                         r"/(?:Users|home|root|opt|nix/store|private/var|var/folders|tmp|private/tmp)/|"
                         r"authorization\s*:|(?:password|access_token|private.key)\s*[=:]|"
                         r"gh[pousr]_[A-Za-z0-9]{20,}|github_pat_)",re.I)

    def visit(part, depth):
        need(depth <= 40, "excessive evidence nesting")
        if type(part) is dict:
            for k, item in part.items():
                need(type(k) is str, "non-string evidence field")
                visit(k, depth+1)
                visit(item, depth+1)
        elif type(part) is list:
            for item in part:
                visit(item, depth+1)
        elif type(part) is str:
            need(len(part) <= 8192 and not suspect.search(part.replace(prefix + "/", "BUILD/")),
                 "unreviewed path or value in retained evidence")
        else:
            need(part is None or type(part) in (int,bool), "invalid observation type")
    visit(value,0)


def negatives(cases,target):
    expected = dict(NEGATIVES)
    if target != MAC:
        expected["changed public suffix list pin"] = "source digest"
    need(cases == expected, "incomplete, unrecognized or wrongly rejected control")


EMPTY_SOURCE_SHA256 = "3e81c58c4d9b695d0cf52a695369706b9c00c28accb9cfb0a670caa27e1572ec"


def inspect_negative(info, observed, target):
    """Match the built negative to the inspected image, not just another repeated digest."""
    identity._fields(info,("command","target","source","machine","image","size","exports","signature",
                           "identity","version","inspected_ns","load_metadata","export_metadata"),
                     "unusable provider inspection")
    mac = target == MAC
    for key in ("image","load_metadata","export_metadata"):
        identity._hex(info[key])
    identity._number(info["size"], "inspected file size", 32<<20)
    identity._number(info["inspected_ns"], "inspection time")
    flags = (["-dynamiclib","-Wl,-install_name,"+gmp.DARWIN_LINK,"-current_version","16.0.0",
              "-compatibility_version","16.0.0","-fvisibility=hidden"] if mac else
             ["-fPIC","-shared","-Wl,-soname,libgmp.so.10"])
    need(info["source"]==EMPTY_SOURCE_SHA256==observed["inputs"]["source"]
         and info["command"]==flags and info["target"]==target
         and info["machine"]==targets.TARGETS[target].machine
         and info["image"]==observed["inputs"]["private"]==observed["observed"]["private"]
         and info["signature"]==("ad-hoc" if mac else None)
         and info["identity"]==(gmp.DARWIN_LINK if mac else "libgmp.so.10")
         and info["version"]==("16.0.0" if mac else None)
         and info["exports"]==([] if mac else ["rc_empty_library"])
         and (not mac or info["export_metadata"]==_sha(b""))
         and info["inspected_ns"]<=observed["start"], "wrong negative fixture or inspection")


def diagnostic(actual, observed, target, required):
    label=observed["case"]
    need(label in ("missing","no-symbols"), "wrong diagnostic category")
    present=label=="no-symbols"
    symbol=actual.get("symbol") if type(actual) is dict else None
    if present:
        need(symbol in {name.partition("@")[0] for name in required}, "missing unrelated symbol")
    else:
        need(symbol is None,"library absence cannot name an import")
    expected = dict(case=label, target=target, app=observed["inputs"]["executable"],
                    provider=gmp.name(target), private=observed["inputs"]["private"],status=observed["status"],
                    pid=observed["events"][0]["pid"], stderr=observed["stderr_sha256"],
                    reason="missing import" if present else "missing library",symbol=symbol)
    need(identity.encode(actual)==identity.encode(expected) and expected["stderr"]!=_sha(b""),
         "mismatched loader failure observation")


def _loader_record(case, result, payload, target):
    negative = case in ("missing","no-symbols")
    keys = {"calls", "case", "end", "events", "inputs", "loaded", "marker", "observed", "pty_sha256",
            "pty_size", "start", "status", "stderr_present", "stderr_sha256"}
    if negative:
        keys.update(("no_marker","expected_exit"))
    identity._fields(result, keys, "loader observation")
    need(case == result["case"] and result["stderr_present"] is True, "wrong replacement case")
    for field in ("pty_sha256","stderr_sha256"):
        identity._hex(result[field])
    for key in ("start", "end"):
        identity._number(result[key], "test time")
    for key in ("calls","loaded","marker","pty_size"):
        need(type(result[key]) is int and result[key] >= 0, "invalid loader count")
    inputs = result["inputs"]
    identity._fields(inputs, {"executable","pristine","private",
                              "alternative" if negative or case=="fallback" else "proposed"} |
                     ({"source"} if negative else set()), "loader input")
    for name,digest in inputs.items():
        if name != "private" or case not in ("missing","fallback"):
            identity._hex(digest)
        else:
            need(digest is None,"private provider should be absent")
    need(inputs == result["observed"] and inputs["pristine"] == payload["original"],
         "loader inputs changed or stale")
    app = {"fallback":payload["control"],"relinked":payload["relinked"]}.get(case,payload["original"])
    need(inputs["executable"] == app, "wrong executable observed")
    if "alternative" in inputs:
        need(inputs["alternative"] == payload["replacement"], "wrong controlled alternative")
    else:
        expected = payload["library"] if case=="normal" else payload["replacement"]
        need(inputs["private"] == inputs["proposed"] == expected, "wrong replacement observed")
    if negative:
        need(inputs["source"] == EMPTY_SOURCE_SHA256, "wrong empty fixture source")
        if case=="no-symbols":
            need(inputs["private"] not in {payload[k] for k in
                 ("original","relinked","library","control","replacement")}, "known subject used as bad provider")
    expected = (-6 if target == MAC else 127) if negative else 0
    events = result["events"]
    stages = ["spawned","drained","waited"] if negative else ["spawned","drained","exit-check","waited"]
    need(type(events) is list and [e["event"] for e in events] == stages, "missing final wait or intervention")
    previous, seen = result["start"], 0
    for i, observation in enumerate(events):
        identity._fields(observation, ("event","pid","exit","monotonic_ns","size"), "child observation")
        identity._number(observation["pid"],"process ID")
        code = observation["exit"]
        need(observation["pid"] == events[0]["pid"] and previous <= observation["monotonic_ns"] <= result["end"]
             and seen <= observation["size"] <= result["pty_size"]
             and (code is None if i==0 else type(code) is int and code == expected),
             "invalid child status, timing or output")
        previous,seen = observation["monotonic_ns"],observation["size"]
    need(seen == result["pty_size"] and type(result["status"]) is int and result["status"]==expected,
         "unexpected loader exit")
    if negative:
        need(result["no_marker"] is True and result["expected_exit"] is True,
             "missing loader-specific failure")
    if negative or case=="normal":
        need(result["calls"]==result["loaded"]==result["marker"]==0, "unexpected GMP marker")
    else:
        need(result["loaded"]==1 and result["calls"]>0 and result["marker"]==result["calls"]+1,
             "missing active replacement")


def replacement_cases(values, row, active=None):
    identity._fields(values, ("observations","diagnostics","library","original","relinked","replacement",
                              "control","import_count","relink_inputs","inspection","route","required",
                              "window","subjects"), "substitution evidence")
    identity._fields(values["observations"], CASES, "loader cases")
    identity._fields(values["diagnostics"], ("missing","no-symbols"), "loader diagnostics")
    for key in ("library","original","relinked","replacement","control"):
        identity._hex(values[key])
    identity._number(values["import_count"], "GMP import count")
    target = row["target"]
    files = row["files"]
    need(values["original"] == files["bin/repoconductor"]["sha256"]
         and values["library"] == files["lib/"+gmp.name(target)]["sha256"]
         and values["control"] != values["original"] and values["replacement"] != values["library"],
         "wrong tested or replacement identity")
    for case in CASES:
        _loader_record(case,values["observations"][case],values,target)
    required = values["required"]
    need(type(active) is list and sorted(set(active)) == required and len(required)==values["import_count"],
         "wrong active GMP API")
    window = values["window"]
    identity._fields(window,("begin","end","scope"),"loader measurement window")
    identity._number(window["begin"],"start time")
    identity._number(window["end"],"completion time")
    need(window["scope"]==intent.digest(dict(run=row["run"],job=row["job_id"],target=target,asset=row["sha256"])),
         "stale loader scope")
    previous=window["begin"]
    identity._fields(values["subjects"], CASES, "launch identities")
    for label in CASES:
        record=values["observations"][label]
        subject=values["subjects"][label]
        identity._fields(subject,("inputs_id","before","after","started","waited","case","scope"),"launch snapshot")
        identity._hex(subject["inputs_id"])
        need(subject["case"]==label and subject["scope"]==window["scope"]
             and subject["before"]==intent.digest(record["inputs"])==subject["after"]
             and previous<=subject["started"]==record["start"]<=subject["waited"]==record["end"]<=window["end"],
             "mismatched launch identity or window")
        previous=record["end"]
    inspect_negative(values["inspection"],values["observations"]["no-symbols"],target)
    need(values["inspection"]["inspected_ns"]>=values["observations"]["missing"]["end"],
         "stale negative fixture")
    for label in ("missing","no-symbols"):
        diagnostic(values["diagnostics"][label],values["observations"][label],target,required)
    route = values["route"]
    identity._fields(route,("target","provider","subject","original","lookup","search","signature",
                            "load_metadata"),"fallback evidence")
    identity._hex(route["load_metadata"])
    mac = target == MAC
    need(route["subject"]==values["control"] and route["original"]==values["original"]
         and route["provider"]==values["replacement"] and route["target"]==target
         and route["lookup"]==("@rpath/libgmp.10.dylib" if mac else "libgmp.so.10")
         and route["search"]==("@loader_path/../alt" if mac else "$ORIGIN/../alt")
         and route["signature"]==("ad-hoc" if mac else None)
         and not {values["library"], values["replacement"], values["control"]} &
                 {values["original"],values["relinked"]}
         and len({values["library"],values["replacement"],values["control"]})==3,"wrong controlled provider route")
    identity._fields(values["relink_inputs"], ("recipe","plan","original_plan","map","binary","provider"),
                     "relink input")
    for item in values["relink_inputs"].values():
        identity._hex(item)
    need(values["relink_inputs"]["recipe"] == files["licenses/source/scripts/rebuild.py"]["sha256"]
         and values["relink_inputs"]["provider"] == values["replacement"], "unbound rebuild inputs")
    # Only the verified relative loader tokens contain intentional "..".
    guard({k:v for k,v in values.items() if k not in ("route","inspection")},target)


def replacement_observations(work, target, original_plan):
    import replacement
    import relink
    result = json.loads((work / "replacement.json").read_bytes())
    proof = work / "loader-evidence"
    observations, messages, subjects = {}, {}, {}
    window = json.loads((proof/"window.json").read_bytes())
    for case in CASES:
        data = json.loads((proof / (case+".final.json")).read_bytes())
        raw = (proof / (case+".final.stderr")).read_bytes()
        pty = (proof / (case+".final.pty")).read_bytes()
        need(_sha(raw) == data["stderr_sha256"] and _sha(pty) == data["pty_sha256"] and
             len(pty) == min(data["pty_size"],65536) and data["marker"] == raw.count(gmp.MARK.encode()),
             "loader observation does not match the captured streams")
        if case in ("missing", "no-symbols"):
            earlier = json.loads((proof / (case+".observed.json")).read_bytes())
            need(earlier["status"] == data["status"] and earlier["events"] == data["events"][:-1]
                 and earlier["stderr_sha256"] == data["stderr_sha256"], "loader changed before wait")
            text = raw.decode()
            replacement.loader_error(target,data["status"],case=="no-symbols",text)
            messages[case]=result["contrast"]["failures"][case]["subject"]
            need(result["contrast"]["failures"][case]["diagnostic"]==text,
                 "failure diagnostic changed before sealing")
        first=json.loads((proof/(case+".before.json")).read_bytes())
        need(first["inputs"]==first["observed"]==data["inputs"] and first["start"]==data["start"]
             and not first["events"] and not first["stderr_present"], "unexpected initial observation")
        phases=("before","observed" if case in ("missing","no-symbols") else "screen","final")
        snapshots=[json.loads((proof/f"{case}.{phase}.identity").read_bytes()) for phase in phases]
        need(all(s["phase"]==key and s["case"]==case and s["stable"] is True
                 and s["input_id"]==snapshots[0]["input_id"] for key,s in zip(phases,snapshots,strict=True)),
             "file changed during fixture")
        subjects[case]=dict(inputs_id=snapshots[0]["input_id"],case=case,scope=window["scope"],
                            before=intent.digest(first["inputs"]),after=intent.digest(data["observed"]),
                            started=first["start"],waited=data["end"])
        observations[case] = data
    values = {k:result[k] for k in ("library","original","relinked","replacement","import_count")}
    program = work / "relink/program"
    inspection=json.loads((proof/"bad-image.json").read_bytes())
    for name,key in [("bad-header","load_metadata"),("bad-exports","export_metadata")]:
        need(archives.digest(proof/name)==inspection[key],"wrong empty provider inspection")
    values.update(control=result["contrast"]["control"], diagnostics=messages, observations=observations,
                  inspection=inspection, route=result["contrast"]["route"], required=result["required"],
                  window=window, subjects=subjects,
                  relink_inputs=dict(recipe=archives.digest(Path(__file__).with_name("rebuild.py")),
                    plan=archives.digest(program / "plan.json"), original_plan=archives.digest(original_plan),
                    map=archives.digest(program / "link.map"), binary=archives.digest(Path((program / "binary").read_text().strip())),
                    provider=relink.provider(work / "relink", target)[1]["sha256"]))
    return values


def map_names(target):
    import native_audit
    result = {"app.map":"bin/repoconductor","app.symbols":"bin/repoconductor"}
    for program in native_audit.OWNERS:
        file = ("libexec/" if program=="toybox" else
                "libexec/ssh/" if program.startswith("ssh") else identity.CORE) + program
        result[program + ".map"] = file
    if target != MAC:
        import linux_loader
        for library in native_audit.LINUX:
            result[library + ".map"] = (linux_loader.SPAKE if library=="spake.so" else "lib/"+library)
    return result


def layout(target):
    return {
        "build":{"plan.json","history.json","inputs.json","build-settings.json","source-lock.json"},
        "linkage":{"loader.json","native.json","maps.json","dashboard.json","compiler.json",
                   "interfaces.json", *map_names(target)},
        "provenance":{"obligations.json","source-evidence.json"},
        "replacement":{"substitution.json","relink-plan.json","relink.map","relink.symbols","relink-links.json"},
        "negative":{"challenges.json"},
        "runtime":{"behavior.json","tls.json","operations.json"},
    }


def filenames(target):
    groups = layout(target)
    result = set().union(*groups.values())
    need(set(groups)==identity.CHECKS and len(result)==sum(map(len,groups.values())),
         "ambiguous evidence layout")
    return result


def read(path):
    need(0 < archives.size(path) <= MAX_JSON, "invalid primary file size")
    return path.read_bytes()


def write_group(directory, row, key, blobs):
    need(type(blobs) is dict and blobs.keys() == layout(row["target"])[key],
         "missing or extra primary evidence")
    record = index(row,key,blobs)
    for name,payload in blobs.items():
        with (directory/name).open("xb") as file:
            file.write(payload)
    return intent.digest(record)


def bound(directory,row):
    """Rebuild the six independent indexes using actual member bytes."""
    identity._receipt(row,row["run"],False)
    result = {}
    for key,names in layout(row["target"]).items():
        raw = identity._read(directory / (key+".json"))
        check = row["checks"][key]
        need(_sha(raw) == check["sha256"], "changed native report")
        description = identity.decode(raw)
        digest = description["evidence_sha256"]
        identity._hex(digest)
        expected = dict(schema=1,run=row["run"],target=row["target"],job_id=row["job_id"],
                        archive=row["sha256"],check=key,count=check["count"],status="passed",evidence_sha256=digest)
        need(raw == identity.encode(expected), "mismatched proof context")
        files = {name:read(directory/name) for name in names}
        computed = index(row,key,files)
        check_binding(row,key,identity.encode(computed),digest)
        result[key] = computed
    return result
