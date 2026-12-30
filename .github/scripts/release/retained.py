"""Recheck the native evidence using the reviewed tooling, never the received code."""

from collections import Counter
import hashlib
import json
from pathlib import Path
import platform
import re
import shutil
import stat
import tempfile

import archives
import build_history
import compile_evidence
import darwin_loader
import evidence
import gmp
from gmp import need
import identity
import intent
import interface_evidence
import interface_sources
import linux_loader
import map_evidence
import native_audit
import provenance
import relink as kit_relink
import sources
import targets

MAC = "macos-arm64"
HISTORY = ("stage", "start_ns", "end_ns", "timeout", "exit", "failure", "log", "size")


def document(path, *, canonical=True):
    data = evidence.read(path)
    value = json.loads(data.decode(), object_pairs_hook=identity._object,
                       parse_constant=identity._reject_float, parse_float=identity._reject_float)
    need(type(value) is dict and value and (not canonical or identity.encode(value)==data),
         "unrecognized native evidence document")
    return value


def context(row):
    return dict(schema=1,target=row["target"],run=row["run"],job=row["job_id"],archive=row["sha256"],
                files=intent.digest(row["files"]))


def check_context(value,row):
    need(identity.encode(value)==identity.encode(context(row)), "unbound build evidence")


def commands(values,target=MAC):
    identity._fields(values,("commands",),"runtime log")
    rows = values["commands"]
    need(type(rows) is list and 0 < len(rows) < 5000, "missing or excessive command observations")
    observed, forms = Counter(), Counter()
    keys = ("start_ns","end_ns","tool","operation","shape","argv_sha256","status","stdout_size","stderr_size",
            "stdout_sha256","stderr_sha256")
    allowed = {
        "repoconductor": ("--version","--help","dashboard"),
        "ssh": ("ssh-settings",),
        "git": ("--exec-path","init","add","commit","clone","config","for-each-ref","ls-files","ls-tree",
                "pull","push","remote","rev-parse","show","status","submodule","switch","configuration",
                "credential","remote-http","remote-https","remote-ftp","remote-ftps","branch"),
    }
    for item in rows:
        identity._fields(item,keys,"runtime observation")
        op = item["operation"]
        need(op in allowed.get(item["tool"], ()), "unexpected child or action")
        shape = item["shape"]
        expected = {
            "switch":[["switch","-q","-c","witness"]],
            "dashboard":[["--path","--no-recurse","--debug"]],
            "ssh-settings":[["-G","-T","-F"],["-v","-G","-T","-F"]],
            "configuration":[["-c","http.sslBackend","remote-https","probe"],
                             ["-c","core.sshCommand","config","--get"]],
            "credential":[["-c","credential.helper","-c","credential.helper","credential","fill"]],
        }.get(op,[[op]])
        need(shape in expected, "wrong command option positions")
        forms[tuple(shape)]+=1
        for field in ("argv_sha256","stdout_sha256","stderr_sha256"):
            identity._hex(item[field])
        for field in ("start_ns","end_ns"):
            identity._number(item[field],"runtime timestamp")
        need(item["start_ns"] <= item["end_ns"] and
             all(type(item[k]) is int and 0 <= item[k] < 4_000_000 for k in ("stdout_size","stderr_size")),
             "invalid child observations")
        status = item["status"]
        need(type(status) is int and (status == 0 or status==255 and op=="ssh-settings"
             or status==128 and op=="configuration" and shape[1]=="http.sslBackend"), "unexpected command exit")
        observed[(op,status)] += 1
    for op in ("--version","--help","credential"):
        need(observed[op,0] == 2, "wrong command count")
    for op in ("dashboard","--exec-path","show","status","rev-parse","remote-http","remote-https",
               "remote-ftp","remote-ftps","configuration","ssh-settings","ls-tree","ls-files"):
        need(observed[op,0]>0, "missing runtime control")
    need(observed["ssh-settings",255]==3 and observed["ssh-settings",0]==11
         and observed["configuration",128] > 0, "missing rejected configuration")
    for op,n in (("switch",1),("remote-http",1),("remote-https",3),("remote-ftp",1),("remote-ftps",1)):
        need(observed[op,0]==n,"wrong switch or ordinary helper observations")
    need(forms["-c","http.sslBackend","remote-https","probe"]==10
         and forms["-c","core.sshCommand","config","--get"]==int(target==MAC),
         "different backend or system client comparisons")
    return observed


def _runtime(data, calls, target):
    expected = dict(entry_points=2,status_and_filter=True,excluded_and_tags_unchanged=True,prompt_refused=True,
                    file_fetch=True,cancel_unchanged=True,file_push_readback=True,manual_journal=True,lazygit=True,
                    plain_ssh_recordings=1,mixed_ssh_recordings=2,private_inventories=3,runtime_refusals=8,
                    ssh_configs=11,ssh_rejections=3,synthetic_helpers=2,local_hook_diagnostic=True)
    if target==MAC:
        expected.update(apple_command_config=True,helper_capabilities=10,backend_rejections=6)
    else:
        expected.update(helper_capabilities=9,backend_rejections=7)
        identity._hex(data.get("idn"))
        result = data.get("linux")
        need(type(result) is dict and result.get("target")==target and
             set(result.get("controls",{})) == linux_loader.PRIVATE, "missing Linux loader observations")
        expected.update(idn=data["idn"],linux=result)
    values = data.get("readback")
    identity._fields(values,("local_before","remote_before","local_after","remote_after",
                             "fetch_before","fetch_after","cancelled_snapshot"),"Git effect evidence")
    for k,v in values.items():
        identity._hex(v,64 if k=="cancelled_snapshot" else 40)
    need(values["local_before"]==values["remote_before"]==values["fetch_before"]
         and values["local_after"]==values["remote_after"]!=values["local_before"]
         and values["fetch_after"]!=values["fetch_before"], "wrong Git readback")
    expected["readback"] = values
    need(identity.encode(data)==identity.encode(expected), "unknown or missing runtime control")
    observed = commands(calls,target)
    need(observed["configuration",128]==data["backend_rejections"], "wrong rejected backend count")
    evidence.guard(data,target)


def _mapping(data,kind,target,root):
    manifest,replay = map_evidence.project(data,kind,target,root)
    checked = map_evidence.verify_projection(replay,manifest,kind,target,root,original=data)
    need(checked["original_verified"] is True, "map not verified against original")
    return manifest,replay


def _collect_maps(root,target,native):
    files, meta = {}, {}
    candidates = {}
    if target != MAC:
        for path in (root/"maps/cc").glob("*/link.map"):
            candidates.setdefault(archives.digest(path),[]).append(path)
    for name in evidence.map_names(target):
        if name.startswith("app."):
            path = root / "program" / ("link.map" if name.endswith(".map") else "symbols")
        elif name.removesuffix(".map") in native_audit.OWNERS:
            path = root / "maps" / name
        else:
            library = evidence.map_names(target)[name]
            key = native["libraries"][library]["link_map"]
            path, = candidates[key]
        kind = name.rsplit(".",1)[-1]
        meta[name],files[name] = _mapping(evidence.read(path),kind,target,root)
    files["maps.json"] = identity.encode(meta)
    return files


def _relink(root,target):
    folder = root / "verification/relink"
    meta,files = {},{}
    meta["builds"] = document(folder.parent / "kit-verified.json")
    kit_relink.check_pair(folder.parent, target, meta["builds"])
    for kind,filename in (("map","link.map"),("symbols","symbols")):
        record,raw = _mapping(evidence.read(folder / "program" / filename),kind,target,folder)
        meta[kind] = record
        files["relink."+kind] = raw
    binary = folder/"stage/bin/repoconductor"
    loaded = map_evidence.verify_loaded(files["relink.map"],binary.read_bytes(),target,folder,manifest=meta["map"])
    meta["image"] = {k:v for k,v in loaded.items() if k != "owners"}
    files["relink-links.json"] = identity.encode(meta)
    files["relink-plan.json"] = evidence.read(folder / "program/plan.json")
    return files


def _contextual_settings(root,target):
    config = root/"program/cabal.project"
    directives = config.read_text().splitlines()
    need(any(" -fforce-recomp " in line and "-lgmp " in line for line in directives),
         "missing dashboard linker flags")
    values = dict(cabal_project=directives, generated_sha256=archives.digest(config),
                  platform=targets.TARGETS[target].host, python=platform.python_version(),
                  jobs={"native":4,"pkgconf":1,"cabal":1}, zero_ar_date="1",
                  sdk_gmp="11.0" if target==MAC else None)
    return values


def collect(root,target,run,job,packed):
    """Produce the six typed groups. No raw PTY or command log is eligible for transfer."""
    need(root==evidence.root_path(target), "noncanonical evidence root")
    work=root/"verification"
    history=[build_history.read(root/"build-history" if name in build_history.BUILD else work/"history",name)
             for name in build_history.expected(target)]
    build_history.validate(history,build_history.expected(target))
    row=dict(target=target,job_id=job,run=run,files=packed["files"],sha256=packed["sha256"])
    source = document(root/"origin.json")["snapshot"]
    records = {
        "build":{"plan.json":evidence.read(root/"program/plan.json"),
                 "history.json":identity.encode({"stages":history}),
                 "build-settings.json":identity.encode(_contextual_settings(root,target)),
                 "inputs.json":identity.encode(dict(context=context(row),source=source)),
                 "source-lock.json":identity.encode(sources.lock(target))},
        "linkage":{name:evidence.read(root/file) for name,file in
                   (("native.json","runtime-link.json"),("dashboard.json","application-link.json"),
                    ("compiler.json","compiler.json"),("interfaces.json","interfaces.json"),
                    ("loader.json","loader.json"))},
        "provenance":{"obligations.json":evidence.read(root/"obligations.json"),
                      "source-evidence.json":identity.encode({
                          "review":run["inputs"],"target":target,"bindings":provenance.anchors()["decisions"]})},
        "runtime":{"behavior.json":evidence.read(work/"runtime.json"),
                   "tls.json":evidence.read(work/"curl.json"),"operations.json":evidence.read(work/"operations.json")},
        "negative":{"challenges.json":evidence.read(work/"negative.json")},
        "replacement":{"substitution.json":identity.encode(evidence.replacement_observations(
            work,target,root/"program/plan.json")), **_relink(root,target)},
    }
    records["linkage"].update(_collect_maps(root,target,document(root/"runtime-link.json")))
    need({k:set(v) for k,v in records.items()}==evidence.layout(target), "incomplete primary evidence")
    return records


def _build(row,folder):
    import link_audit
    target = row["target"]
    root = evidence.root_path(target)
    approved = document(folder/"inputs.json")
    identity._fields(approved,("context","source"),"build scope")
    check_context(approved["context"],row)
    source = approved["source"]
    identity._fields(source,("source","tree","files","epoch"),"source checkout")
    identity._number(source["epoch"],"source epoch",2**32-1)
    need(all(source[k]==row["run"][k] for k in ("source","tree")), "wrong checkout origin")
    for path,digest in source["files"].items():
        need(re.fullmatch(r"[A-Za-z0-9._+/-]+", path) and not path.startswith("/")
             and ".." not in path.split("/"), "unknown source checkout path")
        identity._hex(digest)
    need(document(folder/"source-lock.json")==sources.lock(target), "unexpected source lock")
    for name in ("plan.json","relink-plan.json"):
        plan = document(folder/name,canonical=False)
        evidence.guard(plan,target)
        expected = root if name=="plan.json" else root/"verification/relink"
        need(link_audit._layout(target,plan)[0]==expected, "wrong Cabal plan origin")
    logs = document(folder/"history.json")
    identity._fields(logs,("stages",),"stage sequence")
    build_history.validate(logs["stages"], build_history.expected(target))
    settings = document(folder/"build-settings.json")
    identity._fields(settings, ("cabal_project","generated_sha256","platform","python","jobs",
                                "zero_ar_date","sdk_gmp"), "build configuration")
    evidence.guard(settings,target)
    need(settings["platform"]==targets.TARGETS[target].host and
         settings["jobs"]=={"native":4,"pkgconf":1,"cabal":1} and settings["zero_ar_date"]=="1"
         and settings["sdk_gmp"]==("11.0" if target==MAC else None)
         and re.fullmatch(r"3\.13\.\d+", settings["python"]), "wrong native configuration")
    lines=settings["cabal_project"]
    flags = ("-dead_strip,-headerpad,0x400 -optl-Wl,-map," if target==MAC
             else "--gc-sections,-z,now -optl-Wl,-Map=")
    table = " -optl"+str(root/"required-gmp/required.o") if target==MAC else ""
    need(lines==["packages: source","          packages/*","active-repositories: :none","tests: False",
                 "benchmarks: False","write-ghc-environment-files: never","package repoconductor",
                 "  flags: +archive",
                 "  ghc-options: -Werror -optc-Werror -fforce-recomp -split-sections "
                 f"-L{root}/prefix/lib -lgmp -optl-Wl,{flags}{root}/program/link.map{table}"]
         and hashlib.sha256(("\n".join(lines)+"\n").encode()).hexdigest()==settings["generated_sha256"],
         "different dashboard build flags")
    return source, {item["stage"]:item for item in logs["stages"]}


def _inputs(tree, path, target):
    """Materialize exact independently pinned inputs from the received kit as data."""
    directory = tree / "licenses/source/archives"
    expected = {key:pin for key,pin in sources.lock(target).items() if pin["kind"] in ("haskell","native")}
    need({p.name for p in directory.iterdir()}==expected.keys(), "unexpected corresponding source archives")
    path.mkdir(mode=0o700)
    for name,pin in expected.items():
        temp = path / "unpacking"
        sources.extract(directory/name,temp,pin["sha256"])
        package, = temp.iterdir()
        need(package.is_dir() and not package.is_symlink() and
             package.name == ("list-"+pin["url"].rsplit("/",1)[1] if name=="psl.tar.gz"
                              else name.split(".tar.")[0]), "wrong source package")
        package.rename(path/package.name)
        temp.rmdir()


def _materials(folder,tree,row,snapshot):
    target=row["target"]
    findings=document(folder/"obligations.json")
    identity._fields(findings,("materials","sources"),"obligations")
    data=document(folder/"source-evidence.json")
    need(data=={"review":row["run"]["inputs"],"target":target,
                "bindings":provenance.anchors()["decisions"]}, "stale notice review")
    files=tree/"licenses"
    provenance.compare(files,findings["materials"])
    for filename in (*provenance.CATALOG.values(),"credits.json","NOTICE.md","REBUILD.md"):
        need(archives.digest(files/filename)==archives.digest(provenance.HERE/filename),
             "wrong reviewed notice inputs")
    for name,digest in snapshot["files"].items():
        if name.startswith(("app/","test/")) or name in ("LICENSE","repoconductor.cabal","CHANGELOG.md"):
            need(archives.digest(files/"source/project"/name)==digest, "wrong project source kit")
    import rebuild
    kit=files/"source"
    need({f.name for f in (kit/"scripts").iterdir()}==set(rebuild.RECIPES), "incomplete reconstruction kit")
    for name in rebuild.RECIPES:
        need(archives.digest(kit/"scripts"/name)==archives.digest(provenance.HERE/name),
             "wrong relink recipe")
    need(identity.decode((kit/"build.json").read_bytes()) ==
         {"target":target,"epoch":snapshot["epoch"],"tag":row["run"]["tag"]},"wrong kit build identity")
    pins={name:spec for name,spec in sources.lock(target).items() if spec["kind"]!="tool"}
    identity._fields(findings["sources"],pins,"reviewed source inventories")
    for name,details in findings["sources"].items():
        identity._fields(details,("archive","entries","bytes","links","additional_source_notices"),"source survey")
        need(details["archive"]==pins[name]["sha256"],"wrong pinned input in survey")
        identity._number(details["entries"],"source member count",250000)
        identity._number(details["bytes"],"source archive size",8<<30)
        for digest in details["additional_source_notices"].values():
            identity._hex(digest)
        if pins[name]["kind"] in ("native","haskell"):
            _,info=provenance.inspect_source(kit/"archives"/name,pins[name]["sha256"],set())
            # Selected notice texts are checked separately against the
            # approved mapping and may be absent from the additional list.
            more=info.pop("additional_source_notices")
            need(all(details[k]==v for k,v in info.items()) and
                 details["additional_source_notices"].items() <= more.items(), "changed source survey")
    evidence.guard(findings,target)


def _loaders(tree,row,metadata):
    target=row["target"]
    mac=target==MAC
    objects=metadata["objects"]
    if mac:
        darwin_loader._layout(tree)
        expected=set(identity.BINARIES)|{darwin_loader.GMP}
    else:
        expected=set(identity.BINARIES)|{"lib/"+k for k in linux_loader.PRIVATE}|{linux_loader.SPAKE}
        linux_loader._layout(tree,expected|set(linux_loader.TEXT))
    need(metadata["target"]==target and set(objects)==expected,"wrong verified images")
    for name,details in objects.items():
        raw=(tree/name).read_bytes()
        need(hashlib.sha256(raw).hexdigest()==details["sha256"]==row["files"][name]["sha256"],
             "loader image identity changed")
        if mac:
            observed,_,_=darwin_loader._inspect(raw,name)
            if name==darwin_loader.GMP:
                observed["required_exports"]=sorted(symbol for symbol,provider in
                    objects[darwin_loader.APP]["bindings"].items() if provider==gmp.DARWIN_LINK)
            need(identity.encode(details)==identity.encode(observed),"changed Mach-O linkage")
        else:
            needed,soname,search,_=linux_loader._header(raw,name,target)
            need(not search and details["needed"]==needed and details["soname"]==soname,
                 "ELF load records disagree")
    return len(objects)


def _links(folder,tree,row,pristine,logs):
    target=row["target"]
    root=evidence.root_path(target)
    mac=target==MAC
    maps=document(folder/"maps.json")
    native=document(folder/"native.json")
    app=document(folder/"dashboard.json")
    need(set(maps)==set(evidence.map_names(target)), "unexpected maps")
    need(set(native["programs"])==set(native_audit.OWNERS) and
         set(native["libraries"])==(set() if mac else {linux_loader.SPAKE}|{"lib/"+k for k in linux_loader.PRIVATE}),
         "missing native link proof")
    compiled=document(folder/"compiler.json")
    compile_evidence.validate(compiled,target,native,pristine)
    for stage, record in compiled["history"].items():
        need(record["receipt"]==logs[stage] and record["sha256"]==logs[stage]["log"] and record["size"]==logs[stage]["size"],
             "compiler history was replaced")
    for name,image in evidence.map_names(target).items():
        kind=name.rsplit(".",1)[-1]
        manifest=maps[name]
        data=evidence.read(folder/name)
        map_evidence.verify_projection(data,manifest,kind,target,root)
        if kind=="symbols":
            continue
        result=map_evidence.verify_loaded(data,(tree/image).read_bytes(),target,root,manifest=manifest)
        need(result["image_sha256"]==row["files"][image]["sha256"],"map targets another installed file")
        if name=="app.map":
            continue
        program=name.removesuffix(".map")
        if program in native["programs"]:
            unit=native["programs"][program]
            need(unit["installed"][image]==result["image_sha256"],"changed native program")
        else:
            unit=native["libraries"][image]
            need(unit["installed"]==result["image_sha256"],"changed native library")
        need(unit["link_map"]==manifest["sha256"] and
             unit["code"]["text" if mac else ".text"]==result["text_sha256"],"wrong native linker evidence")
        if mac:
            sdk = _sdk_ordinals(data)
            actual = Counter((item["evidence"],item["size"]>0) for item in result["owners"]
                             if item["ordinal"] and item["ordinal"] not in sdk)
            claimed = Counter((item["evidence"],item["live"]) for item in unit["objects"].values())
            need(actual==claimed,"changed live or discarded native member evidence")
    _dashboard(folder,tree,row,pristine,maps,app)
    evidence.guard(native,target)


def _dashboard(folder,tree,row,pristine,maps,app):
    """Reconcile the compiler and source records with the same extracted target."""
    target=row["target"]
    plan=document(folder/"plan.json",canonical=False)
    mapping=maps["app.map"]
    symbols=maps["app.symbols"]
    identity._fields(app, ("graph","interfaces","source_boundary","bignum","selected"), "dashboard proof")
    need(archives.digest(folder/"interfaces.json")==app["interfaces"], "changed dashboard compiler proof")
    need(interface_sources.validate(app["source_boundary"],tree)==target, "wrong dashboard source boundary")
    result=interface_evidence.validate(document(folder/"interfaces.json"),target,plan,app["graph"],
        files=row["files"],source_root=pristine if (pristine / provenance.BOOT).is_dir() else None,
        link_map=evidence.read(folder/"app.map"),symbols=evidence.read(folder/"app.symbols"),
        map_sha256=mapping["replay_sha256"],symbols_sha256=symbols["replay_sha256"],
        original_map_sha256=mapping["sha256"],original_symbols_sha256=symbols["sha256"])
    evidence.guard(app,target)
    return result


def _sdk_ordinals(data):
    table=data.split(b"# Sections:",1)[0]
    return {int(i) for i in re.findall(rb"^\[ *(\d+)\] .*\.tbd$",table,re.M)}


def verify(value,row,folder,archive,workspace,*,checked_tree=None,pristine=None):
    """Repeat semantic checks on independently verified artifact bytes."""
    target=row["target"]
    need(intent.build_run(value,row["run"]["run_id"])==row["run"], "wrong release intent")
    evidence.bound(folder,row)
    need(archives.digest(archive)==row["sha256"] and archives.size(archive)==row["size"],
         "changed native archive")
    with tempfile.TemporaryDirectory(dir=workspace) as temp:
        private=Path(temp)
        tree=checked_tree
        if tree is None:
            tree=private/"tree"
            need(archives.unpack(archive,tree,row["sha256"])==row["files"],"wrong delivered inventory")
        need(archives.inventory(tree)==row["files"],"unverified extracted tree")
        source,logs=_build(row,folder)
        _materials(folder,tree,row,source)
        if pristine is None:
            pristine=private/"pristine"
            _inputs(tree,pristine,target)
        _links(folder,tree,row,pristine,logs)
        graph=document(folder/"loader.json")
        count=_loaders(tree,row,graph)
        cases=document(folder/"challenges.json")
        evidence.negatives(cases,target)
        observations=document(folder/"behavior.json")
        _runtime(observations,document(folder/"operations.json"),target)
        tls=document(folder/"tls.json")
        need(tls["target"]==target and tls["rejected_ca_settings"]==2 and tls["observations"],
             "missing trust and override evidence")
        evidence.guard(tls,target)
        replacement=document(folder/"substitution.json")
        if target==MAC:
            active=graph["objects"][darwin_loader.GMP]["required_exports"]
        else:
            active=graph["objects"][linux_loader.APP]["bindings"]
        evidence.replacement_cases(replacement,row,active)
        relink=document(folder/"relink-links.json")
        identity._fields(relink,("map","symbols","image","builds"),"relink proof")
        kit_relink.validate(relink["builds"], row, replacement, relink)
        evidence.guard(relink["builds"], target)
        for kind in ("map","symbols"):
            map_evidence.verify_projection(evidence.read(folder/("relink."+kind)),relink[kind],kind,target,
                                           evidence.root_path(target)/"verification/relink")
        need(relink["image"]["image_sha256"]==replacement["relinked"] and
             replacement["relink_inputs"]["map"]==relink["map"]["sha256"] and
             replacement["relink_inputs"]["plan"]==archives.digest(folder/"relink-plan.json") and
             replacement["relink_inputs"]["original_plan"]==archives.digest(folder/"plan.json"),
             "stale relink observations")
        counts=dict(build=len(row["files"]), linkage=count, runtime=len(observations),
                    provenance=len(document(folder/"obligations.json")["materials"]),
                    negative=len(cases),replacement=len(evidence.CASES))
        need(counts=={k:v["count"] for k,v in row["checks"].items()},"disputed native evidence counts")
