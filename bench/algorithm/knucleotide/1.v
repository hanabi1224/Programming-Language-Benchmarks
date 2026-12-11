// The Computer Language Benchmarks Game
// https://salsa.debian.org/benchmarksgame-team/benchmarksgame/
//
// knucleotide: count overlapping k-mers of the >THREE FASTA section.
// Single-threaded implementation using a rolling 2-bit-per-base code.
module main

import os

const targets = ['GGT', 'GGTA', 'GGTATT', 'GGTATTTTAATT', 'GGTATTTTAATTTATAGT']

fn base_code(c u8) int {
	return match c {
		`A`, `a` { 0 }
		`C`, `c` { 1 }
		`G`, `g` { 2 }
		`T`, `t` { 3 }
		else { -1 }
	}
}

fn code_of(s string) u64 {
	mut code := u64(0)
	for ch in s {
		code = (code << 2) | u64(base_code(ch))
	}
	return code
}

fn read_three(path string) ![]u8 {
	data := os.read_bytes(path)!
	mut seq := []u8{cap: data.len}
	mut in_three := false
	mut i := 0
	for i < data.len {
		mut j := i
		for j < data.len && data[j] != `\n` {
			j++
		}
		if i < j && data[i] == `>` {
			if in_three {
				break
			}
			line := data[i..j]
			if line.len > 6 && line[1..6].bytestr() == 'THREE' {
				in_three = true
			}
		} else if in_three {
			for k in i .. j {
				c := base_code(data[k])
				if c >= 0 {
					seq << u8(c)
				}
			}
		}
		i = j + 1
	}
	return seq
}

struct Freq {
	name  string
	count i64
}

fn print_frequencies(labels []string, counts []i64, total i64) {
	mut entries := []Freq{cap: labels.len}
	for idx, name in labels {
		entries << Freq{name, counts[idx]}
	}
	entries.sort_with_compare(fn (a &Freq, b &Freq) int {
		if a.count != b.count {
			return if a.count > b.count { -1 } else { 1 }
		}
		return if a.name < b.name { -1 } else { 1 }
	})
	mut out := []string{cap: entries.len + 1}
	for e in entries {
		out << '${e.name} ${f64(e.count) * 100.0 / f64(total):.3f}'
	}
	out << ''
	println(out.join('\n'))
}

fn main() {
	args := os.args
	path := if args.len > 1 { args[1] } else { '25000_in' }
	seq := read_three(path) or { panic(err) }
	n := seq.len

	mut mono := [4]i64{}
	mut di := [16]i64{}
	mut target_codes := []u64{cap: targets.len}
	mut target_masks := []u64{cap: targets.len}
	mut target_counts := []i64{len: targets.len}
	for t in targets {
		target_codes << code_of(t)
		target_masks << ((u64(1) << (2 * t.len)) - 1)
	}

	mut code := u64(0)
	for pos, base in seq {
		mono[base]++
		code = ((code << 2) | u64(base))
		if pos >= 1 {
			di[code & 0xF]++
		}
		for ti, t in targets {
			if pos >= t.len - 1 && (code & target_masks[ti]) == target_codes[ti] {
				target_counts[ti]++
			}
		}
	}

	bases := ['A', 'C', 'G', 'T']
	mut mono_counts := []i64{cap: 4}
	for v in mono {
		mono_counts << v
	}
	print_frequencies(bases, mono_counts, i64(n))
	mut di_labels := []string{cap: 16}
	for a in bases {
		for b in bases {
			di_labels << a + b
		}
	}
	mut di_counts := []i64{cap: 16}
	// di[] is indexed by (first << 2) | second with A=0 C=1 G=2 T=3,
	// which matches the nested A,C,G,T label order above.
	for v in di {
		di_counts << v
	}
	di_total := if n > 1 { i64(n - 1) } else { i64(1) }
	print_frequencies(di_labels, di_counts, di_total)

	mut out := []string{cap: targets.len}
	for ti, t in targets {
		out << '${target_counts[ti]}\t${t}'
	}
	println(out.join('\n'))
}
