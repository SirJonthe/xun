#include "tests.h"
#include "../hw/xkb.h"
#include "../hw/xout.h"

CC0_UTEST_BEGIN(xb_compile_amestros)
{
	const chars::view source_files[] = {
		chars::view{"xun/amestros/kernel/main.xb",     27, 0},
		chars::view{"xun/amestros/kernel/time.xb",     27, 0},
		chars::view{"xun/amestros/kernel/device.xb",   29, 0},
		chars::view{"xun/amestros/kernel/syscall.xb",  30, 0},
		chars::view{"xun/amestros/kernel/string.xb",   29, 0},
		chars::view{"xun/amestros/kernel/stdio.xb",    28, 0},
		chars::view{"xun/amestros/kernel/shell.xb",    28, 0},
		chars::view{"xun/amestros/kernel/firmware.xb", 31, 0},
		chars::view{"xun/amestros/kernel/disk.xb",     28, 0},
		chars::view{"xun/amestros/kernel/fs.xb",       25, 0}
	};
	XWORD binary[32768];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out n = xb(
		source_files, sizeof(source_files) / sizeof(source_files[0]),
		LIBB,
		xcc_binary{ binary, sizeof(binary) / sizeof(XWORD) },
		1024
	);
	print_err(n);
	CC0_UTEST_ASSERT(n.errors, ==, 0);
	CC0_UTEST_ASSERT(n.binary.size, >, 0);
}
CC0_UTEST_END(xb_compile_amestros, false)

CC0_UTEST_BEGIN(xb_source_symbols_are_private)
{
	const chars::view source_files[] = {
		chars::view{"xun/tests/src/private_a.xb", 26, 0},
		chars::view{"xun/tests/src/private_b.xb", 26, 0}
	};
	XWORD binary[256];
	xcc_out out = xb(
		source_files, 2, LIBB,
		xcc_binary{binary, sizeof(binary) / sizeof(XWORD)}
	);
	//print_err(out);
	CC0_UTEST_ASSERT(out.errors, !=, 0);
}
CC0_UTEST_END(xb_source_symbols_are_private, false)

CC0_UTEST_BEGIN(xb_private_symbols_may_share_names)
{
	const chars::view source_files[] = {
		chars::view{"xun/tests/src/private_duplicate_a.xb", 36, 0},
		chars::view{"xun/tests/src/private_duplicate_b.xb", 36, 0}
	};
	XWORD binary[256];
	xcc_out out = xb(
		source_files, 2, LIBB,
		xcc_binary{binary, sizeof(binary) / sizeof(XWORD)}
	);
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
}
CC0_UTEST_END(xb_private_symbols_may_share_names, false)

CC0_UTEST_BEGIN(xb_shell_command_dispatch)
{
	const char CODE[] = R"(
		auto calls = 0;
		#include "xun/amestros/kernel/shell.xb"
		#include "xun/amestros/kernel/string.xb"
		printf(format, values) {}
		gets(buf, n) { return 0; }
		d_hwscan() { return 0; }
		d_find_hw(id, from_port) { return 0; }
		d_init_tty() {}
		d_require_hw(id, from_port) { return 0; }
		d_printf(format, values) {}
		d_gets(buf, n) { return 0; }
		fopen(path, flags) { return 0; }
		fclose(fp) { return 0; }
		feof(fp) { return 0; }
		fread(buffer, count, fp) { return 0; }
		fprint(fp, text) { return 0; }
		fprintf(fp, format, values) { return 0; }
		d_init_monitor(mode) {}
		d_init_monitor_txtmode() {}
		d_monitor_getxy(x_ptr, y_ptr) {}
		d_monitor_setxy(x, y) {}
		d_monitor_txtclear() { return 0; }
		d_init_keyboard() {}
		d_init_diskreader() {}
		s_load_bootdisk() {}
		i_print_sys_info() {}
		sleep(ms) { return 0; }
		run(bin, argc, argv) { return 0; }
		shutdown() { return 0; }
		reboot() { ++calls; return 1; }
		main(a,b) {
			auto input[] = "reboot";
			if (sh_exec_line(input, 6) != EXIT_SUCCESS) { calls += 2; }
			if (sh_exec_line(input, 5) != -1) { calls += 4; }
		}
	)";
	XWORD binary[16384];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 16384, 0}, 256);
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(1);
	CC0_UTEST_ASSERT(m.Peek(globals).u, ==, 1);
}
CC0_UTEST_END(xb_shell_command_dispatch, false)

CC0_UTEST_BEGIN(xb_shell_power_control)
{
	for (const char *command : {"shutdown", "reboot"}) {
		const std::string code = std::string(R"(
			#include "xun/amestros/kernel/time.xb"
			#include "xun/amestros/kernel/device.xb"
			#include "xun/amestros/kernel/firmware.xb"
			#include "xun/amestros/kernel/string.xb"
			#include "xun/amestros/kernel/shell.xb"
			printf(format, values) { return 0; }
			gets(buf, n) { return 0; }
			fopen(path, flags) { return 0; }
			fclose(fp) { return 0; }
			feof(fp) { return 0; }
			fread(buffer, count, fp) { return 0; }
			fprint(fp, text) { return 0; }
			fprintf(fp, format, values) { return 0; }
			init_syscall_table() {}
			main(a,b) {
				auto input[] = ")") + command + R"(";
				sh_exec_line(input, strlen(input));
				asm wfi.
			}
		)";
		XWORD binary[16384];
		xcc_out out = xb(init_lexer(chars::view{code.c_str(), unsigned(code.size()), 0}), LIBB, xcc_binary{binary, 16384, 0}, 256);
		print_err(out);
		CC0_UTEST_ASSERT(out.errors, ==, 0);
		Computer m(true);
		m.PowerOn();
		m.BootDisk(binary, out.binary.size);
		m.Run(10);
		CC0_UTEST_ASSERT(m.IsPoweredOff(), ==, (std::strcmp(command, "shutdown") == 0));
		if (m.IsPoweredOff()) {
			CC0_UTEST_ASSERT(m.Instruction(), ==, XIS::PASS);
		} else {
			CC0_UTEST_ASSERT(m.InstructionPointer(), ==, 0);
			CC0_UTEST_ASSERT(m.StackPointer(), ==, out.binary.size - 1);
			CC0_UTEST_ASSERT(m.Peek(0).u, ==, binary[0].u);
		}
	}
}
CC0_UTEST_END(xb_shell_power_control, false)

CC0_UTEST_BEGIN(xb_keyboard_burst)
{
	const char CODE[] = R"(
		auto first[16], second[16];
		#include "xun/amestros/kernel/time.xb"
		#include "xun/amestros/kernel/device.xb"
		#include "xun/amestros/kernel/firmware.xb"
		#include "xun/amestros/kernel/string.xb"
		init_syscall_table() {}
		main(a,b) {
			irq_init();
			d_gets(first, sizeof(first));
			d_gets(second, sizeof(second));
		}
	)";
	XWORD binary[16384];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 16384, 0}, 256);
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Keyboard kb;
	Computer m(true);
	m.Connect(kb, 14);
	m.PowerOn();
	kb.PowerOn();
	const U16 globals = call_xb(m, binary, out.binary.size);
	m.Run(10);
	CC0_UTEST_ASSERT(m.IsWaitingForInput(), ==, true);

	// Overlapping presses must not replay Z when A changes on the next tick.
	kb.SetActive(Keyboard::KB_Z);
	kb.Cycle();
	kb.SetActive(Keyboard::KB_A);
	kb.SetActive(Keyboard::KB_A);
	kb.Cycle();
	kb.SetInactive(Keyboard::KB_Z);
	kb.SetInactive(Keyboard::KB_A);
	auto tap = [&kb](unsigned key) {
		kb.SetActive(key);
		kb.SetInactive(key);
	};
	tap(Keyboard::KB_L);
	tap(Keyboard::KB_L);
	tap(Keyboard::KB_X);
	tap(Keyboard::KB_BACKSPACE);
	kb.SetActive(Keyboard::KB_MOD_SHIFT);
	tap(Keyboard::KB_B);
	tap(Keyboard::KB_ENTER);
	tap(Keyboard::KB_Y);
	kb.SetInactive(Keyboard::KB_MOD_SHIFT);
	tap(Keyboard::KB_A);
	tap(Keyboard::KB_ENTER);
	kb.Run(50);
	m.Run(10);
	CC0_UTEST_ASSERT(m.IsPoweredOff(), ==, true);
	const U16 first = m.Peek(globals).u;
	const U16 second = m.Peek(first + 16).u;
	const char expected[] = "zallB";
	for (unsigned i = 0; i < sizeof(expected); ++i) {
		CC0_UTEST_ASSERT(m.Peek(first + i).u, ==, expected[i]);
	}
	CC0_UTEST_ASSERT(m.Peek(second).u, ==, 'Y');
	CC0_UTEST_ASSERT(m.Peek(second + 1).u, ==, 'a');
	CC0_UTEST_ASSERT(m.Peek(second + 2).u, ==, 0);
}
CC0_UTEST_END(xb_keyboard_burst, false)
