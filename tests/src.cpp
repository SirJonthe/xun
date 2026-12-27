#include "tests.h"

CC0_UTEST_BEGIN(xb_compile_firmware)
{
	const chars::view source_files[] = {
		chars::view{"xun/amestros/kernel/main.xb", 27, 0}
	};
	XWORD binary[16384];
	clear_mem(binary, sizeof(binary) / sizeof(XWORD));
	xcc_out n = xb(
		source_files, 1,
		LIBB,
		xcc_binary{ binary, sizeof(binary) / sizeof(XWORD) },
		256
	);

	print_err(n);
	CC0_UTEST_ASSERT(n.binary.size, >, 0);
}
CC0_UTEST_END(xb_compile_firmware, false)

CC0_UTEST_BEGIN(xb_shell_command_dispatch)
{
	const char CODE[] = R"(
		auto calls = 0;
		#include "xun/amestros/kernel/shell.xb"
		#include "xun/amestros/kernel/string.xb"
		printf(format, values) {}
		reboot() { ++calls; return 1; }
		main(a,b) {
			auto input[] = "reboot";
			if (sh_exec_line(input, 6) != EXIT_SUCCESS) { calls += 2; }
			if (sh_exec_line(input, 5) != -1) { calls += 4; }
		}
	)";
	XWORD binary[4096];
	xcc_out out = xb(init_lexer(chars::view{CODE, sizeof(CODE), 0}), LIBB, xcc_binary{binary, 4096, 0}, 256);
	print_err(out);
	CC0_UTEST_ASSERT(out.errors, ==, 0);
	Computer m(true);
	m.PowerOn();
	m.BootDisk(binary, out.binary.size);
	m.Run(1);
	CC0_UTEST_ASSERT(m.Peek(out.binary.size + 4).u, ==, 1);
}
CC0_UTEST_END(xb_shell_command_dispatch, false)

CC0_UTEST_BEGIN(xb_shell_power_control)
{
	for (const char *command : {"shutdown", "reboot"}) {
		const std::string code = std::string(R"(
			#include "xun/amestros/kernel/time.xb"
			#include "xun/amestros/kernel/device.xb"
			#include "xun/amestros/kernel/firmware.xb"
			#include "xun/amestros/kernel/syscall.xb"
			#include "xun/amestros/kernel/string.xb"
			#include "xun/amestros/kernel/stdio.xb"
			#include "xun/amestros/kernel/shell.xb"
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
