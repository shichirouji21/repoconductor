"""Imports are not sufficient to establish which exported implementation is in use."""

import unittest
from unittest.mock import patch

import interface_routes as routes
import interface_evidence as evidence
import link_audit as audit


class Routes(unittest.TestCase):
    def test_incoming_reference_is_not_a_comment(self):
        for part in ("import  -/  System.Posix", "import safe System.Posix.ByteString",
                     "unfolding: System.Process.CommunicationHandle.Internal.closeCommunicationHandle",
                     "unfolding: System.Posix.dlopen", "SystemziPosixziDynamicLinker",
                     "direct module dependencies: unix-2.8.7.0:System.Posix",
                     "  re-exported module(s): [System.Posix.ByteString]"):
            with self.subTest(part=part), self.assertRaises(ValueError):
                audit._imports("Foo", ("interface Foo 9103\nexports:\n" + part + "\n").encode())
        for part in ("System.Posix.Files", "System.Posix.ByteString.FilePath", "System.Posix.User.ByteString"):
            routes.inspect("Foo", "import  -/  " + part)

    def test_ambiguity_even_when_a_good_owner_exists(self):
        table = {"u": {"System.Posix": None}, "p": {"Alias": ["u","System.Posix"]}}
        with self.assertRaisesRegex(ValueError, "alias"):
            routes.owners(table, {"unix": {"id":"u"}, "process":{"id":"p"}})

    def test_unrelated_or_circular_renames(self):
        graph = {"a":{"depends":["b"]}, "b":{"depends":["c"]}, "c":{"depends":[]}}
        table = {"a":{"Foo":["c","Foo"]},"b":{"Foo":["c","Foo"]},"c":{"Foo":None}}
        evidence._aliases(table, graph)
        with patch.dict(table["b"], Foo=None), self.assertRaisesRegex(ValueError, "re-export"):
            evidence._aliases(table, graph)
        with patch.dict(table["c"], Foo=["a","Foo"]), self.assertRaisesRegex(ValueError, "circular"):
            evidence._aliases(table, graph)

    def test_rts_is_not_an_sdk_path_exception_for_other_units(self):
        for field in ("library-dirs", "library-dirs-static", "dynamic-library-dirs", "include-dirs"):
            sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/"
            path = sdk + ("include/ffi" if field == "include-dirs" else "lib")
            root = evidence.Path("/private/tmp/repoconductor-build-macos-arm64")
            evidence._directory(root, "rts-1.0.2", field, path)
            for args in ((root,"unix",field,path),(root,"rts-1.0.2","ld-options",path),
                         (root,"rts-1.0.2",field,path+"/../other"),(root,"rts-1.0.2",field,path+"/sub"),
                         (root.parent,"rts-1.0.2",field,path)):
                with self.assertRaisesRegex(ValueError, "registration path"):
                    evidence._directory(*args)


if __name__ == "__main__":
    unittest.main()
