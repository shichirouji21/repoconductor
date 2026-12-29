"""Fresh observers must discriminate a contradictory yet well-formed negative."""

from copy import deepcopy
import hashlib
import unittest

import evidence
import gmp
import identity
import intent
import replacement


def h(text):
    return hashlib.sha256(text.encode()).hexdigest()


SOURCE = "3e81c58c4d9b695d0cf52a695369706b9c00c28accb9cfb0a670caa27e1572ec"
TARGET = "macos-arm64"


def sample():
    original, provider, alternate, control = map(h, ("app","good","marked","fallback"))
    values=dict(original=original,library=provider,replacement=alternate,control=control,relinked=original)
    args = dict(private=h("unusable"),pristine=original,executable=original,alternative=alternate,source=SOURCE)
    events = [dict(event=label, exit=code, pid=42, monotonic_ns=i, size=0)
              for i,(label,code) in enumerate((("spawned",None),("drained",-6),("waited",-6)),2)]
    result=dict(case="no-symbols", inputs=args, observed=dict(args), loaded=0, calls=0, marker=0,
                start=1,end=6,events=events, stderr_present=True,stderr_sha256=h("symbol not found"),
                pty_sha256=h(""),pty_size=0,status=-6,expected_exit=True,no_marker=True)
    return result,values


class LoaderControls(unittest.TestCase):
    def test_bad_image_cannot_be_a_good_provider_or_program(self):
        row,values=sample()
        evidence._loader_record("no-symbols",row,values,TARGET)
        for digest in [*values.values(),None]:
            broken=deepcopy(row)
            broken["inputs"]["private"]=broken["observed"]["private"]=digest
            with self.subTest(digest=digest),self.assertRaises(ValueError):
                evidence._loader_record("no-symbols",broken,values,TARGET)
        row["inputs"]["source"]=row["observed"]["source"]=h("other")
        with self.assertRaises(ValueError):
            evidence._loader_record("no-symbols",row,values,TARGET)

    def test_abi_fixture_agrees_with_inspection_and_streams(self):
        row,values=sample()
        known=dict(target=TARGET, source=SOURCE, command=replacement.empty_flags(TARGET),
                   machine="arm64", image=h("unusable"), exports=[], signature="ad-hoc",
                   identity=gmp.DARWIN_LINK, version="16.0.0", inspected_ns=1,
                   load_metadata=h("header"), export_metadata=h(""), size=16000)
        evidence.inspect_negative(known,row,TARGET)
        for field,value in (("image",h("different")),("source",h("another")),("signature",None),
                            ("identity",gmp.LINUX_LINK),("version","0.0.0"),("exports",["___gmpn_add"]),
                            ("command",[]),("machine","x86_64"),("size",True),("inspected_ns",4)):
            with self.subTest(field=field),self.assertRaises(ValueError):
                evidence.inspect_negative(known|{field:value},row,TARGET)

    def test_unknown_import_or_capture(self):
        row,values=sample()
        diag={"case":"no-symbols","status":-6,"target":TARGET,"stderr":row["stderr_sha256"],
              "private":row["inputs"]["private"],"app":values["original"],"symbol":"___gmpn_add",
              "pid":42,"reason":"missing import","provider":gmp.name(TARGET)}
        evidence.diagnostic(diag,row,TARGET,["___gmpn_add"])
        for field,value in (("symbol","___gmpn_unknown"),("private",h("different")),
                            ("reason","not found"),("stderr",h("")),("status",-11),("pid",43),
                            ("provider","libother.dylib"),("target","linux-arm64")):
            with self.assertRaises(ValueError):
                evidence.diagnostic(diag|{field:value},row,TARGET,["___gmpn_add"])

    def test_signature_and_argument_pin(self):
        self.assertEqual(h(replacement.EMPTY_SOURCE),SOURCE)
        self.assertIn("-fvisibility=hidden",replacement.empty_flags(TARGET))
        self.assertIn("-Wl,-soname,libgmp.so.10",replacement.empty_flags("linux-x64"))


def complete():
    row, values = sample()
    base = dict(run={"source":"1"*40},job_id=71,target=TARGET,sha256=h("archive"),files={
        "bin/repoconductor":{"sha256":values["original"]},
        "lib/libgmp.10.dylib":{"sha256":values["library"]},
        "licenses/source/scripts/rebuild.py":{"sha256":h("recipe")}})
    scope = intent.digest(dict(run=base["run"],job=71,target=TARGET,asset=base["sha256"]))
    required=["___gmpn_add","___gmpn_mul"]
    route = dict(provider=values["replacement"], subject=values["control"], original=values["original"],
                 lookup="@rpath/libgmp.10.dylib",search="@loader_path/../alt",signature="ad-hoc",
                 target=TARGET,load_metadata=h("header"))
    inspection=dict(target=TARGET, source=SOURCE, command=replacement.empty_flags(TARGET),machine="arm64",
                    image=h("unusable"), size=16000, exports=[], signature="ad-hoc",
                    identity=gmp.DARWIN_LINK, version="16.0.0", inspected_ns=28,
                    load_metadata=h("header"), export_metadata=h(""))
    relink = dict(recipe=h("recipe"),plan=h("plan"),original_plan=h("original_plan"),
                  map=h("map"),binary=h("linked"),provider=values["replacement"])
    result=values|dict(diagnostics={},observations={},required=required,import_count=2,route=route,
                       inspection=inspection,window=dict(scope=scope,begin=1,end=100),subjects={},relink_inputs=relink)
    for n,case in enumerate(evidence.CASES,1):
        inputs = dict(pristine=values["original"],
                      executable=values["control"] if case=="fallback" else values["original"])
        if case in ("missing","no-symbols","fallback"):
            inputs.update(alternative=values["replacement"],private=None)
        else:
            good=values["library" if case=="normal" else "replacement"]
            inputs.update(private=good,proposed=good)
        low=10*n
        probe=dict(case=case,inputs=inputs,observed=dict(inputs),start=low,end=low+6,stderr_present=True,
                   stderr_sha256=h(case),pty_sha256=h(""),pty_size=0)
        if case in ("missing","no-symbols"):
            inputs.update(source=SOURCE)
            if case=="no-symbols":
                inputs.update(private=h("unusable"))
            probe.update(observed=dict(inputs),status=-6,marker=0,calls=0,loaded=0,
                         expected_exit=True,no_marker=True)
            steps=["spawned","drained","waited"]
            result["diagnostics"][case]=dict(case=case,status=-6,app=values["original"],target=TARGET,
                private=inputs["private"],provider=gmp.name(TARGET),stderr=h(case),pid=42+n,
                symbol=required[0] if case=="no-symbols" else None,
                reason="missing import" if case=="no-symbols" else "missing library")
        else:
            steps=["spawned","drained","exit-check","waited"]
            marked=int(case!="normal")
            probe.update(status=0,marker=marked*37,calls=marked*36,loaded=marked)
        probe["events"]=[dict(pid=42+n,size=0,monotonic_ns=low+1+i,event=event,
                              exit=probe["status"] if i else None) for i,event in enumerate(steps)]
        result["observations"][case]=probe
        result["subjects"][case]=dict(case=case,scope=scope,inputs_id=h(case),before=intent.digest(inputs),
            after=intent.digest(inputs),started=low,waited=low+6)
    return base,result,required


class FullRecords(unittest.TestCase):
    def test_complete_replay_and_contradictions(self):
        row,values,active=complete()
        evidence.replacement_cases(values,row,active)
        for field in ("library","replacement","control","original"):
            changed=deepcopy(values)
            case=changed["observations"]["no-symbols"]
            digest=values[field]
            case["inputs"]["private"]=case["observed"]["private"]=digest
            changed["subjects"]["no-symbols"].update(before=intent.digest(case["inputs"]),
                                                    after=intent.digest(case["inputs"]))
            changed["diagnostics"]["no-symbols"]["private"]=digest
            changed["inspection"]["image"]=digest
            # Re-encode the jointly forged result independent of transport hashes.
            with self.subTest(role=field),self.assertRaises(ValueError):
                evidence.replacement_cases(identity.decode(identity.encode(changed)),row,active)
        for route,bad in (
            (["window","scope"],h("stale")), (["subjects","missing","waited"],11),
            (["inspection","inspected_ns"],10), (["route","provider"],h("unrelated")),
            (["diagnostics","no-symbols","symbol"],"___gmpn_unknown"),
            (["observations","changed","status"],-6), (["observations","normal","events"],[]),
            (["subjects","relinked","started"],10), (["route","search"],"/usr/lib"),
            (["relink_inputs","provider"],h("unrelated"))):
            changed=deepcopy(values)
            obj=changed
            for key in route[:-1]:
                obj=obj[key]
            obj[route[-1]]=bad
            with self.subTest(route=route),self.assertRaises(ValueError):
                evidence.replacement_cases(changed,row,active)
        for case in evidence.CASES:
            changed=deepcopy(values)
            del changed["subjects"][case]
            with self.assertRaises(ValueError):
                evidence.replacement_cases(changed,row,active)


if __name__=="__main__":
    unittest.main()
