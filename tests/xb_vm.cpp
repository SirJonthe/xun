#include "tests.h"

CC0_UTEST_BEGIN(xb_vm_loaded_program)
{
	const char HOST[] = R"(
		auto base = 0x4000;
		main(argc, argv) {
			auto bin = base, n = 2;
			if (bin(0, 0) != 0) { return 1; }
			return bin(n, {"test", "OK"});
		}
	)";
	const char GUEST[] = R"(
		static expected[] = "OK";
		auto calls = 0;
		check(s) { return s[0] == expected[0] && s[1] == expected[1]; }
		main(argc, argv) {
			++calls;
			if (argc) {
				if (argc != 2 || calls != 1 || !check(argv[1])) { return 2; }
				return 0xfefe;
			}
		}
	)";
	XWORD host[512], guest[512];
	xcc_out h = xb(init_lexer(chars::view{HOST, sizeof(HOST), 0}), LIBB, xcc_binary{host, 512, 0});
	xcc_out g = xb(init_lexer(chars::view{GUEST, sizeof(GUEST), 0}), LIBB, xcc_binary{guest, 512, 0});
	print_err(h);
	print_err(g);
	CC0_UTEST_ASSERT(h.errors, ==, 0);
	CC0_UTEST_ASSERT(g.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	call_xb(m, host, h.binary.size);
	for (unsigned i = 0; i < g.binary.size; ++i) {
		m.Poke(0x4000 + i, guest[i]);
	}
	for (unsigned call = 0; call < 2; ++call) {
		for (unsigned i = 0; i < 1000 && m.InstructionPointer() != 0x4000; ++i) {
			m.Cycle();
		}
		CC0_UTEST_ASSERT(m.InstructionPointer(), ==, 0x4000);
		const U16 a = m.StackOffsetA(), b = m.StackOffsetB(), c = m.StackOffsetC();
		const U16 sp = m.StackPointer(), resume = m.Peek(sp - 2).u;
		for (unsigned i = 0; i < 1000 && m.InstructionPointer() != resume; ++i) {
			m.Cycle();
		}
		CC0_UTEST_ASSERT(m.InstructionPointer(), ==, resume);
		CC0_UTEST_ASSERT(m.StackOffsetA(), ==, a);
		CC0_UTEST_ASSERT(m.StackOffsetB(), ==, b);
		CC0_UTEST_ASSERT(m.StackOffsetC(), ==, c);
		CC0_UTEST_ASSERT(m.StackPointer(), ==, sp - 3);
		CC0_UTEST_ASSERT(m.Peek(sp - 3).u, ==, (call ? 0xfefe : 0));
	}
	m.Run(1);
	CC0_UTEST_ASSERT(m.IsPoweredOff(), ==, true);
	CC0_UTEST_ASSERT(m.Peek(h.binary.size + 1).u, ==, 0xfefe);
}
CC0_UTEST_END(xb_vm_loaded_program, false)

CC0_UTEST_BEGIN(xb_vm_extern)
{
	// Each caller copies the next image into a local array, as a loader would.
	const char *sources[] = {
		R"(
			auto total = 10;
			add(a, b, strings) {
				if (strings[0][0] != 'A') { return 0; }
				total += a * 100 + b * 10 + strings[0][0];
				return total;
			}
			main(argc, argv) {
				auto image[512], src = 0x4000, i = 0;
				while (i < 512) { image[i] = src[i]; ++i; }
				if (image(1, {add}) != 42) { return 1; }
				return total;
			}
		)",
		R"(
			auto n = 40;
			next() { return ++n; }
			main(argc, argv) {
				auto image[512], src = 0x5000, i = 0;
				while (i < 512) { image[i] = src[i]; ++i; }
				if (image(2, {argv[0], next}) != 1) { return 0; }
				return n;
			}
		)",
		R"(
			#include <extern>
			auto marker = 7;
			local(x) { return marker + x; }
			main(argc, argv) {
				auto first = extern(argv[1], 0, 0);
				if (extern(argv[0], 3, {2, 3, {"A"}}) != 305) { return 0; }
				if (extern(argv[1], 0, 0) != 42) { return 0; }
				return extern(local, 1, {first}) == 48;
			}
		)"
	};
	Computer m(true);
	m.PowerOn();
	U16 result = 0;
	for (unsigned i = 0; i < 3; ++i) {
		XWORD binary[512];
		const chars::view code{sources[i], unsigned(std::strlen(sources[i])), 0};
		xcc_out out = xb(init_lexer(code), LIBB, xcc_binary{binary, 512, 0});
		print_err(out);
		CC0_UTEST_ASSERT(out.errors, ==, 0);
		if (!i) {
			call_xb(m, binary, out.binary.size);
			result = out.binary.size + 1;
		} else {
			for (unsigned j = 0; j < out.binary.size; ++j) {
				m.Poke(0x3000 + i * 0x1000 + j, binary[j]);
			}
		}
	}
	m.Run(1000);
	CC0_UTEST_ASSERT(m.IsPoweredOff(), ==, true);
	CC0_UTEST_ASSERT(m.Peek(result).u, ==, 305);
}
CC0_UTEST_END(xb_vm_extern, false)

CC0_UTEST_BEGIN(xb_vm_global_var_assignment)
{
	const char CODE[] = "auto a = 0xfefe;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_global_var_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (1) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_early_exit_assignment_true)
{
	const char CODE[] = "auto x = 0; auto i = 0; const N = 16; main(a,b) { if (i >= N) { x = 1; return; } x = 2; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 2)
}
CC0_UTEST_END(xb_vm_if_early_exit_assignment_true, false)

CC0_UTEST_BEGIN(xb_vm_if_early_exit_assignment_false)
{
	const char CODE[] = "auto x = 0; auto i = 16; const N = 16; main(a,b) { if (i >= N) { x = 1; return; } x = 2; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 1)
}
CC0_UTEST_END(xb_vm_if_early_exit_assignment_false, false)

CC0_UTEST_BEGIN(xb_vm_if_true_assignment)
{
	const char CODE[] = "auto x = 0x00fe; auto y = 10; auto z = 20; main(a,b) { if (y < z) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_true_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_false_assignment)
{
	const char CODE[] = "auto x = 0x00fe; auto y = 10; auto z = 20; main(a,b) { if (y > z) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_false_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_true_fn_assignment)
{
	const char CODE[] = "auto x = 0x00fe; y() { return 10; } z() { return 20; } main(a,b) { if (y() < z()) { x = 0xfe00; } }";
	XWORD binary[256];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_true_fn_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_false_fn_assignment)
{
	const char CODE[] = "auto x = 0x00fe; y() { return 10; }; z() { return 20; }; main(a,b) { if (y() > z()) { x = 0xfe00; } }";
	XWORD binary[256];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_false_fn_assignment, false)

CC0_UTEST_BEGIN(xb_vm_irq_dispatch_across_layouts)
{
	// Each extra function declaration shifts the handler address by three words.
	for (const char *padding : {"", "pad() {}"}) {
		const std::string code = std::string("auto calls = 0; ") + padding + R"(
			handler() { ++calls; }
			main(a,b) {
				auto table[] = {handler, 0};
				auto irq = 0;
				if (irq < 2 && table[irq]) {
					auto fn = table[irq];
					fn();
				}
				if (irq < 2 && table[1]) { handler(); }
			}
		)";
		XWORD binary[512];
		xcc_out out = xb(init_lexer(chars::view{code.c_str(), unsigned(code.size()), 0}), LIBB, xcc_binary{binary, 512, 0});
		print_err(out);
		CC0_UTEST_ASSERT(out.errors, ==, 0);
		Computer m(true);
		m.PowerOn();
		const U16 globals = call_xb(m, binary, out.binary.size);
		m.Run(1);
		CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 1);
	}
}
CC0_UTEST_END(xb_vm_irq_dispatch_across_layouts, false)

CC0_UTEST_BEGIN(xb_vm_logical_nonzero_operands)
{
	const char CODE[] = R"(
		auto calls = 0;
		const both = 2 && 4;
		const either = 0 || 4;
		side_effect() { ++calls; return 4; }
		main(a,b) {
			auto x = 2;
			if (x || side_effect()) { calls += 2; }
			if (0 && side_effect()) { calls += 4; }
			if ((x && 4) == 1 && (0 || x) == 1 && (x || 0) == 1) { calls += 8; }
			if (both == 1 && either == 1 && (x & 4) == 0 && (x | 4) == 6) { calls += 16; }
		}
	)";
	XWORD binary[512];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 512, 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 26);
}
CC0_UTEST_END(xb_vm_logical_nonzero_operands, false)

CC0_UTEST_BEGIN(xb_vm_inline_arguments)
{
	const char CODE[] = R"xb(
		auto result = 0, i = 1;
		first(p) { return p[0]; }
		check(a, fmt, p, b) {
			if (fmt[0] != '\n' || fmt[1] != 'X' || fmt[2] != 0) { return 0; }
			fmt[1] = 'Y';
			if (p[2][0] != 'Y' || p[2][1] != 0) { return 0; }
			return a * 1000 + p[0] * 100 + p[1][0] * 10 + b;
		}
		main(a,b) {
			auto fn = check;
			result = 5 + fn(i++, "\nX", {i++, {first({i++})}, "Y"}, i++);
			if (0 && first({i++})) { result = 0; }
			auto after = 17;
			if (i != 5 || after != 17 || first("") != 0) { result = 0; }
		}
	)xb";
	XWORD binary[2048];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 2048, 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(10);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 1239);
}
CC0_UTEST_END(xb_vm_inline_arguments, false)

CC0_UTEST_BEGIN(xb_vm_inline_stack_reuse)
{
	const char CODE[] = R"xb(
		auto result = 0;
		first(p) { return p[0]; }
		use(ch, p) { return ch + p[0] + p[1][0]; }
		main(a,b) {
			auto i = 0;
			while (i < 20) {
				result += use(first(")\"//"), {i++, {1}});
			}
			auto after = 17;
			result += after;
		}
	)xb";
	XWORD binary[1024];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 1024, 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(10);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 20 * (')' + 1) + 190 + 17);
}
CC0_UTEST_END(xb_vm_inline_stack_reuse, false)

CC0_UTEST_BEGIN(xb_vm_nested_auto_arrays)
{
	const char CODE[] = R"(
		auto result = 0, table[] = {{1, 2}, {3, 4}}, guard = 7;
		read(p) { return p[0]; }
		main(a,b) {
			auto i = 0;
			while (i < 3) {
				auto x[3] = {i++, {i++, {"ok"}}, i++}, tail = 8;
				read({"overwrite", {9, 10}});
				table[1][1] += x[1][0];
				if (sizeof(x) == 3 && x[0] == 0 && x[2] == 2 && x[1][1][0][1] == 'k') {
					result = tail + guard + table[1][1];
				}
			}
			auto after = 11;
			result += after;
		}
	)";
	XWORD binary[2048];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 2048, 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(10);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 31);
}
CC0_UTEST_END(xb_vm_nested_auto_arrays, false)

CC0_UTEST_BEGIN(xb_vm_mutable_array_pointer)
{
	const char CODE[] = R"(
		auto result = 0;
		read(p) { return p[0]; }
		main(a,b) {
			auto y = {1, 2, 3};
			result = sizeof(y) + read(y);
			auto p = y;
			result += sizeof(p);
			auto x[] = {1, 2, 3};
			result += sizeof(x);
		}
	)";
	XWORD binary[1024];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 1024, 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(10);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 6);
}
CC0_UTEST_END(xb_vm_mutable_array_pointer, false)

CC0_UTEST_BEGIN(xb_vm_if_and11_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (1&&1) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_and11_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_and10_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (1&&0) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_and10_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_and01_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (0&&1) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_and01_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_and00_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (0&&0) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_and00_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_or11_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (1||1) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_or11_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_or10_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (1||0) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_or10_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_or01_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (0||1) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_if_or01_assignment, false)

CC0_UTEST_BEGIN(xb_vm_if_or00_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (0||0) { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0x00fe)
}
CC0_UTEST_END(xb_vm_if_or00_assignment, false)

CC0_UTEST_BEGIN(xb_vm_while)
{
	const char CODE[] = "auto x = 0xfefe - 10; main(a,b) { a = 10; while (a > 0) { x = x + 1; a = a - 1; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_while, false)

CC0_UTEST_BEGIN(xb_vm_else_assignment)
{
	const char CODE[] = "auto x = 0x00fe; main(a,b) { if (0) { x = 0xf0f0; } else { x = 0xfe00; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_else_assignment, false)

CC0_UTEST_BEGIN(xb_vm_global_operator_order)
{
	const char CODE[] = "auto a = 10 - 2 * 3 ^ 4 + 5 & 6 | 7 / 2 % 3;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, (10 - 2 * 3 ^ 4 + 5 & 6 | 7 / 2 % 3))
}
CC0_UTEST_END(xb_vm_global_operator_order, false)

CC0_UTEST_BEGIN(xb_vm_global_var_index)
{
	const char CODE[] = "auto x[2] = { 0x00fe, 0xfe00 }; auto a = x[0]; auto b = x[1];";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 3).u, ==, 0x00fe)
	CC0_UTEST_ASSERT(m.Peek(globals + 4).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_global_var_index, false)

CC0_UTEST_BEGIN(xb_vm_local_var_index_reassign)
{
	const char CODE[] = "auto x[2] = { 0, 0 }; main(a,b) { x[0] = 0x00fe; x[1] = 0xfe00; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0x00fe)
	CC0_UTEST_ASSERT(m.Peek(globals + 2).u, ==, 0xfe00)
}
CC0_UTEST_END(xb_vm_local_var_index_reassign, false)

CC0_UTEST_BEGIN(xb_vm_global_arr_assignment)
{
	const char CODE[] = "auto a[2] = { 0xfefe, 0xefef };";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe)
	CC0_UTEST_ASSERT(m.Peek(globals + 2).u, ==, 0xefef)
}
CC0_UTEST_END(xb_vm_global_arr_assignment, false)

CC0_UTEST_BEGIN(xb_vm_fn_call_return)
{
	const char CODE[] = "fn() {} main(a,b) { fn(); }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);

	U16 FLOW[] = {
		// Meta instructions
		XIS::SVA, XIS::PUT, XIS::SUB,
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUTI, XIS::PUT, XIS::SUB, XIS::MOVD, XIS::LDA,
		XIS::PUT, XIS::RLA,                      // 'main' function pointer storage.
		
		// Now we go to 'fn' head.
		XIS::PUT, XIS::RLA,                      // 'fn' function pointer storage.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'fn' body.

		// Now we jump to 'main' head.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'main' body.

		// Now we jump to 'main' call.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // argc
		XIS::PUT, XIS::RLB, XIS::AT,             // argv
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'main' address on stack.
		XIS::JMP,                                // Jump to 'main'.

		// Now we go to 'main' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT, XIS::SUB,                      // Adjust saved C state to move it back to point to function parameters already on the stack.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP,                                // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                // Save C stack state.
		XIS::LDC,                                // Load C stack state.
		XIS::JMP,                                // Jump back to call site.

		// Now we return to 'fn' call site in 'main'.
		XIS::TOSS,                               // Discard the return value upon returning.
		XIS::LDC,                                // Load C stack state.
		XIS::JMP                                 // Jump back to call site.

		// There are a few additional instructions being executed, but not very important for this test.
	};
	
	Computer m(true);
	m.PowerOn();
	call_xb(m, binary, out.binary.size);
	for (unsigned i = 0; i < sizeof(FLOW) / sizeof(U16); ++i) {
		m.Cycle();
		const U16 I = m.Instruction();
		if (I != FLOW[i]) {
			print_instr(binary, out.binary.size);
		}
		CC0_UTEST_ASSERT(I, ==, FLOW[i]);
	}
}
CC0_UTEST_END(xb_vm_fn_call_return, false)

CC0_UTEST_BEGIN(xb_vm_fn_params_call_return)
{
	const char CODE[] = "fn(a,b) {} main(a,b) { fn(a,b); }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);

	U16 FLOW[] = {
		// Meta instructions
		XIS::SVA, XIS::PUT, XIS::SUB,
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUTI, XIS::PUT, XIS::SUB, XIS::MOVD, XIS::LDA,
		XIS::PUT, XIS::RLA,                      // 'main' function pointer storage.
		
		// Now we go to 'fn' head.
		XIS::PUT, XIS::RLA,                      // 'fn' function pointer storage.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'fn' body.

		// Now we jump to 'main' head.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'main' body.

		// Now we jump to 'main' call.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // argc
		XIS::PUT, XIS::RLB, XIS::AT,             // argv
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'main' address on stack.
		XIS::JMP,                                // Jump to 'main'.

		// Now we go to 'main' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT, XIS::SUB,                      // Adjust saved C state to move it back to point to function parameters already on the stack.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLC, XIS::AT,             // Pass 'a' as parameter to function.
		XIS::PUT, XIS::RLC, XIS::AT,             // Pass 'b' as parameter to function.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP,                                // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT, XIS::SUB,                      // Adjust saved C state to move it back to point to function parameters already on the stack.
		XIS::LDC,                                // Load C stack state.
		XIS::JMP,                                // Jump back to call site.

		// Now we return to 'fn' call site in 'main'.
		XIS::TOSS,                               // Discard the return value upon returning.
		XIS::LDC,                                // Load C stack state.
		XIS::JMP                                 // Jump back to call site.

		// There are a few additional instructions being executed, but not very important for this test.
	};
	
	Computer m(true);
	m.PowerOn();
	call_xb(m, binary, out.binary.size);
	for (unsigned i = 0; i < sizeof(FLOW) / sizeof(U16); ++i) {
		m.Cycle();
		const U16 I = m.Instruction();
		if (I != FLOW[i]) {
			print_instr(binary, out.binary.size);
		}
		CC0_UTEST_ASSERT(I, ==, FLOW[i]);
	}
}
CC0_UTEST_END(xb_vm_fn_params_call_return, false)

CC0_UTEST_BEGIN(xb_vm_recursion)
{
	const char CODE[] = "fn() { fn(); } main(a,b) { fn(); }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);

	U16 FLOW[] = {
		// Meta instructions
		XIS::SVA, XIS::PUT, XIS::SUB,
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUTI, XIS::PUT, XIS::SUB, XIS::MOVD, XIS::LDA,
		XIS::PUT, XIS::RLA,                      // 'main' function pointer storage.
		
		// Now we go to 'fn' head.
		XIS::PUT, XIS::RLA,                      // 'fn' function pointer storage.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'fn' body.

		// Now we jump to 'main' head.
		XIS::PUT, XIS::RLA, XIS::JMP,            // Jump over 'main' body.

		// Now we jump to 'main' call.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // argc
		XIS::PUT, XIS::RLB, XIS::AT,             // argv
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'main' address on stack.
		XIS::JMP,                                // Jump to 'main'.

		// Now we go to 'main' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT, XIS::SUB,                      // Adjust saved C state to move it back to point to function parameters already on the stack.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP,                                // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP,                                // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP,                                // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                // Save C stack state.
		XIS::PUT,                                // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,           // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,             // Put 'fn' address on stack.
		XIS::JMP                                 // Jump to 'fn'.

		// The last 9 instructions will repeat forever.
	};
	
	Computer m(true);
	m.PowerOn();
	call_xb(m, binary, out.binary.size);
	for (unsigned i = 0; i < sizeof(FLOW) / sizeof(U16); ++i) {
		m.Cycle();
		const U16 I = m.Instruction();
		if (I != FLOW[i]) {
			print_instr(binary, out.binary.size);
		}
		CC0_UTEST_ASSERT(I, ==, FLOW[i]);
	}
}
CC0_UTEST_END(xb_vm_recursion, false)

CC0_UTEST_BEGIN(xb_vm_return_stmt)
{
	const char CODE[] = "fn() { return 0xfefe; } auto x = fn();";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);

	U16 FLOW[] = {
		// Meta instructions
		XIS::SVA, XIS::PUT, XIS::SUB,
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUTI, XIS::PUT, XIS::SUB, XIS::MOVD, XIS::LDA,
		XIS::PUT, XIS::RLA,                              // 'main' function pointer storage.
		
		// Now we go to 'fn' head.
		XIS::PUT, XIS::RLA,                              // 'fn' function pointer storage.
		XIS::PUT, XIS::RLA, XIS::JMP,                    // Jump over 'fn' body.

		// Now we go to global variable assignment.
		XIS::PUT,                                        // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,                   // Save return address with offset to return after function call.
		XIS::PUT, XIS::RLB, XIS::AT,                     // Put 'fn' address on stack.
		XIS::JMP,                                        // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                        // Save C stack state.
		XIS::PUT, XIS::RLC, XIS::AT, XIS::PUT, XIS::SUB, // Get the address of the external return value.
		XIS::PUT,                                        // Put the local return value on top of stack.
		XIS::MOVD,                                       // Move the top value of the stack to the external return value address.
		XIS::LDC,                                        // Load C stack state.
		XIS::JMP,                                        // Jump back to call site.

		// Now we end program.
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUT, XIS::RLA, XIS::AT,
		XIS::MOVD, XIS::LDA, XIS::LDA, XIS::JMP, XIS::HALT
	};
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	for (unsigned i = 0; i < sizeof(FLOW) / sizeof(U16); ++i) {
		m.Cycle();
		const U16 I = m.Instruction();
		if (I != FLOW[i]) {
			//print_instr(binary, out.binary.size);
			std::cout << "expected=" << xdebugger::decode(FLOW[i]).str << ", got=" << xdebugger::decode(I).str << std::endl;
		}
		CC0_UTEST_ASSERT(I, ==, FLOW[i]);
	}

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe);
}
CC0_UTEST_END(xb_vm_return_stmt, false)

CC0_UTEST_BEGIN(xb_vm_fn_param_addr)
{
	const char CODE[] = "fn(a,b) { return a+b; } auto x = fn(0xfe00,0x00fe);";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);

	U16 FLOW[] = {
		// Meta instructions
		XIS::SVA, XIS::PUT, XIS::SUB,
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUTI, XIS::PUT, XIS::SUB, XIS::MOVD, XIS::LDA,
		XIS::PUT, XIS::RLA,                              // 'main' function pointer storage.
		
		// Now we go to 'fn' head.
		XIS::PUT, XIS::RLA,                              // 'fn' function pointer storage.
		XIS::PUT, XIS::RLA, XIS::JMP,                    // Jump over 'fn' body.

		// Now we go to global variable assignment.
		XIS::PUT,                                        // Make room for function return value.
		XIS::PUTI, XIS::PUT, XIS::ADD,                   // Save return address with offset to return after function call.
		XIS::PUT,                                        // Push 0xfe00 parameter.
		XIS::PUT,                                        // Push 0x00fe parameter.
		XIS::PUT, XIS::RLB, XIS::AT,                     // Put 'fn' address on stack.
		XIS::JMP,                                        // Jump to 'fn'.

		// Now we go to 'fn' body.
		XIS::SVC,                                        // Save C stack state.
		XIS::PUT, XIS::SUB,                              // Adjust saved C state to move it back to point to function parameters already on the stack.
		XIS::PUT, XIS::RLC, XIS::AT, XIS::PUT, XIS::SUB, // Get the address of the external return value.
		XIS::PUT, XIS::RLC, XIS::AT,                     // Put 'a' on top of the stack.
		XIS::PUT, XIS::RLC, XIS::AT,                     // Put 'b' on top of the stack.
		XIS::ADD,                                        // Compute return value.
		XIS::MOVD,                                       // Move the top value of the stack to the external return value address.
		XIS::LDC,                                        // Load C stack state.
		XIS::JMP,                                        // Jump back to call site.

		// Now we end program.
		XIS::SVA, XIS::PUT, XIS::RLA, XIS::PUT, XIS::RLA, XIS::AT,
		XIS::MOVD, XIS::LDA, XIS::LDA, XIS::JMP, XIS::HALT
	};
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	for (unsigned i = 0; i < sizeof(FLOW) / sizeof(U16); ++i) {
		m.Cycle();
		const U16 I = m.Instruction();
		if (I != FLOW[i]) {
			//print_instr(binary, out.binary.size);
			std::cout << "expected=" << xdebugger::decode(FLOW[i]).str << ", got=" << xdebugger::decode(I).str << std::endl;
		}
		CC0_UTEST_ASSERT(I, ==, FLOW[i]);
	}

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe);
}
CC0_UTEST_END(xb_vm_fn_param_addr, false)

CC0_UTEST_BEGIN(xb_vm_laddr)
{
	const char CODE[] = "auto a = 0x00fe; auto b = &a; main(argc,argv) { *b = 0xfefe; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfefe);
}
CC0_UTEST_END(xb_vm_laddr, false)

CC0_UTEST_BEGIN(xb_vm_pre_inc)
{
	const char CODE[] = "auto a = 10; auto b = ++a;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 11);
	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 11);
}
CC0_UTEST_END(xb_vm_pre_inc, false)

CC0_UTEST_BEGIN(xb_vm_post_inc)
{
	const char CODE[] = "auto a = 10; auto b = a++;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 11);
	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 10);
}
CC0_UTEST_END(xb_vm_post_inc, false)

CC0_UTEST_BEGIN(xb_vm_pre_dec)
{
	const char CODE[] = "auto a = 10; auto b = --a;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 9);
	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 9);
}
CC0_UTEST_END(xb_vm_pre_dec, false)

CC0_UTEST_BEGIN(xb_vm_post_dec)
{
	const char CODE[] = "auto a = 10; auto b = a--;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 9);
	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 10);
}
CC0_UTEST_END(xb_vm_post_dec, false)

CC0_UTEST_BEGIN(xb_vm_comp_add)
{
	const char CODE[] = "auto x = 123; main(a,b) { x += 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123+5)
}
CC0_UTEST_END(xb_vm_comp_add, false)

CC0_UTEST_BEGIN(xb_vm_comp_sub)
{
	const char CODE[] = "auto x = 123; main(a,b) { x -= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123 - 5)
}
CC0_UTEST_END(xb_vm_comp_sub, false)

CC0_UTEST_BEGIN(xb_vm_comp_mul)
{
	const char CODE[] = "auto x = 123; main(a,b) { x *= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123*5)
}
CC0_UTEST_END(xb_vm_comp_mul, false)

CC0_UTEST_BEGIN(xb_vm_comp_div)
{
	const char CODE[] = "auto x = 123; main(a,b) { x /= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123/5)
}
CC0_UTEST_END(xb_vm_comp_div, false)

CC0_UTEST_BEGIN(xb_vm_comp_mod)
{
	const char CODE[] = "auto x = 123; main(a,b) { x %= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123%5)
}
CC0_UTEST_END(xb_vm_comp_mod, false)

CC0_UTEST_BEGIN(xb_vm_comp_and)
{
	const char CODE[] = "auto x = 123; main(a,b) { x &= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123&5)
}
CC0_UTEST_END(xb_vm_comp_and, false)

CC0_UTEST_BEGIN(xb_vm_comp_or)
{
	const char CODE[] = "auto x = 123; main(a,b) { x |= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123|5)
}
CC0_UTEST_END(xb_vm_comp_or, false)

CC0_UTEST_BEGIN(xb_vm_comp_xor)
{
	const char CODE[] = "auto x = 123; main(a,b) { x ^= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123^5)
}
CC0_UTEST_END(xb_vm_comp_xor, false)

CC0_UTEST_BEGIN(xb_vm_comp_lsh)
{
	const char CODE[] = "auto x = 123; main(a,b) { x <<= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123<<5)
}
CC0_UTEST_END(xb_vm_comp_lsh, false)

CC0_UTEST_BEGIN(xb_vm_comp_rsh)
{
	const char CODE[] = "auto x = 123; main(a,b) { x >>= 5; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 123>>5)
}
CC0_UTEST_END(xb_vm_comp_rsh, false)

CC0_UTEST_BEGIN(xb_vm_while_break)
{
	const char CODE[] = "auto x = 0xfefe; main(a,b) { a = 10; while (a > 0) { break; x = x + 1; a = a - 1; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_while_break, false)

CC0_UTEST_BEGIN(xb_vm_while_continue)
{
	const char CODE[] = "auto x = 0xfefe; main(a,b) { a = 10; while (a > 0) { a = a - 1; continue; x = x + 1; } }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_while_continue, false)

CC0_UTEST_BEGIN(xb_vm_def_fn)
{
	const char CODE[] = "fn() { return 0xfefe; } auto x = fn();";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_def_fn, false)

CC0_UTEST_BEGIN(xb_vm_undef_fn)
{
	const char CODE[] = "fn(); auto x = fn(); fn() { return 0xfefe; }";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_undef_fn, false)

CC0_UTEST_BEGIN(xb_vm_static_arr)
{
	const char CODE[] =
		"static INPUT[] = \"aaaaaaaaaaaaaaaaaaaaaaaa\"; \n\
		auto n = 0xfefe;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);

	CC0_UTEST_ASSERT(m.Peek(globals + 1).u, ==, 0xfefe)
}
CC0_UTEST_END(xb_vm_static_arr, false)

/*CC0_UTEST_BEGIN(xb_vm_pre_inc_redir)
{
	const char CODE[] = "auto a = 10; auto b = &a; auto c = ++*b;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 11);
	CC0_UTEST_ASSERT(m.Peek(globals + 2).u, ==, 11);
}
CC0_UTEST_END(xb_vm_pre_inc_redir, false)

CC0_UTEST_BEGIN(xb_vm_post_inc_redir)
{
	const char CODE[] = "auto a = 10; auto b = &a; auto c = *b++;";
	XWORD binary[128];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, sizeof(binary) / sizeof(XWORD), 0});
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1000);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 11);
	CC0_UTEST_ASSERT(m.Peek(globals + 2).u, ==, 10);
}
CC0_UTEST_END(xb_vm_post_inc_redir, false)*/
