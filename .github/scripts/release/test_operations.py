"""Argument positions and per-case evidence for the real offline fixtures."""
from copy import deepcopy
import json
import time
import unittest

import retained
import runtime_probe


def operations():
    """The subset of required command classes, with the exact switch and -c cases."""
    cases = []
    for arg in ("--version","--help"):
        cases.extend([(["repoconductor",arg],0)]*2)
    for op in ("--exec-path","show","status","rev-parse","ls-tree","ls-files"):
        cases.append((["git",op],0))
    cases.append((["git","switch","-q","-c","witness"],0))
    for backend in ("openssl","secure-transport","other","unknown","securetransport","libressl",
                    "gnutls","unsupported","unknown","other"):
        cases.append((["git","-c","http.sslBackend="+backend,"remote-https","probe","private-value"],
                      0 if backend in ("openssl","secure-transport","other") else 128))
    cases.append((["git","-c","core.sshCommand=/usr/bin/ssh","config","--get","core.sshCommand"],0))
    for protocol in ("http","https","ftp","ftps","https","https"):
        cases.append((["git","remote-"+protocol,"probe","private-value"],0))
    cases.extend([(["git","-c","credential.helper=","-c","credential.helper=private-value",
                    "credential","fill"],0)]*2)
    cases.extend([(["ssh","-G","-T","-F","private-value","fixture.invalid"],0)]*11)
    cases.extend([(["ssh","-G","-T","-F","private-value","fixture.invalid"],255)]*3)
    with runtime_probe.observe() as received:
        runtime_probe.observation(time.monotonic_ns(),("repoconductor","--path","private-value"),
                                  0,b"checked",b"",terminal=True)
        for args,code in cases:
            runtime_probe.observation(time.monotonic_ns(),tuple(args),code,b"private-value",b"")
    return received


class OperationTests(unittest.TestCase):
    def test_flag_position(self):
        args=[
            ("git","switch","-q","-c","witness"),
            ("git","-c","core.sshCommand=/usr/bin/ssh","config","--get","core.sshCommand"),
            ("git","-c","http.sslBackend=unknown","remote-https","probe","private-value"),
            ("git","remote-https","probe","private-value"),
            ("git","-c","credential.helper=","credential","fill"),
            ("git","commit","-qm","credential"),
        ]
        with runtime_probe.observe() as received:
            for a in args:
                runtime_probe.observation(time.monotonic_ns(),a,0,b"",b"")
        self.assertEqual([x["operation"] for x in received],
                         ["switch","configuration","configuration","remote-https","credential","commit"])
        self.assertNotIn("private-value",json.dumps(received))

    def test_replay_requires_real_switch_and_neighbors(self):
        rows=operations()
        retained.commands({"commands":rows},"macos-arm64")
        self.assertNotIn("private-value",json.dumps(rows))
        for name in ("switch","configuration","remote-https","credential"):
            i=next(i for i,row in enumerate(rows) if row["operation"]==name)
            for failure in ("rename","drop","shape","duplicate"):
                bad=deepcopy(rows)
                if failure=="rename":
                    bad[i]["operation"]="configuration" if name!="configuration" else "switch"
                elif failure=="drop":
                    del bad[i]
                elif failure=="duplicate":
                    bad.append(deepcopy(bad[i]))
                else:
                    bad[i]["shape"]=["-c","switch","-q","witness"]
                with self.subTest(name=name,failure=failure),self.assertRaises(ValueError):
                    retained.commands({"commands":bad},"macos-arm64")

    def test_unknown_or_wrongly_ordered_inputs(self):
        for args in (("git","-c"), ("git","-c","arbitrary","remote-https"),
                     ("git","switch","-c","-q","witness"),("git","-c","credential.helper=","remote-https"),
                     ("git","-c","http.sslBackend=bad","credential","fill")):
            with self.subTest(args=args), runtime_probe.observe(), self.assertRaises(ValueError):
                runtime_probe.observation(time.monotonic_ns(),args,0,b"",b"")


if __name__=="__main__":
    unittest.main()
