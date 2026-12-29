"""The Darwin dashboard must require the actual reviewed API at load time."""

import hashlib
import unittest

import gmp_table as table


class Required(unittest.TestCase):
    def test_api_matches_pre_table_references(self):
        names = table.required()
        self.assertEqual(len(names), 26)
        self.assertEqual(hashlib.sha256(("\n".join(names) + "\n").encode()).hexdigest(),
                         "f33a712c2ef00a39cd97c0d8c3ffd322ffd747c98070066cb72fdb76c3ee6d3a")
        self.assertEqual(table.assembly().count(".quad "), len(names))
        for value in (names[1:], names + names[:1], names + ["___gmpz_unknown"], list(reversed(names))):
            with self.assertRaises(ValueError):
                table.check_api(value)

    def test_nonlazy_positions(self):
        names = table.required()
        slots = [(2, 128 + i * 8, key, 3, 0) for i, key in enumerate(names)]
        lazy = [(4, i * 8, key, 3, 0) for i, key in enumerate(names)]
        table.coverage((2, 128, len(names) * 8), 3, slots, lazy)
        table.coverage((2, 128, len(names) * 8), 3, slots[::-1], [])
        for bad in (slots[1:], [], slots + slots[:1], lazy, slots + [(1, 0, "___gmpn_extra", 3, 0)],
                    slots + [(2, 128, "_other", 1, 0)]):
            with self.assertRaises(ValueError):
                table.coverage((2, 128, len(names) * 8), 3, bad, lazy)
        for i, value in enumerate((1, 127, names[1], 1, 4)):
            first = list(slots[0])
            first[i] = value
            with self.assertRaises(ValueError):
                table.coverage((2, 128, len(names) * 8), 3, [tuple(first)] + slots[1:], lazy)
        for bad in ([(4, 8, names[0], 1, 0)], [(4, 8, names[0], 3, 8)], slots, lazy + lazy[:1]):
            with self.assertRaises(ValueError):
                table.coverage((2, 128, len(names) * 8), 3, slots, bad)
        for length in (0, 25 * 8, 27 * 8):
            with self.assertRaises(ValueError):
                table.coverage((2, 128, length), 3, slots, lazy)


if __name__ == "__main__":
    unittest.main()
