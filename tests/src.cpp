#include "tests.h"
#include "../hw/xkb.h"
#include "../hw/xout.h"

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

CC0_UTEST_BEGIN(xb_keyboard_burst)
{
	const char CODE[] = R"(
		auto first[16], second[16];
		#include "xun/amestros/kernel/time.xb"
		#include "xun/amestros/kernel/device.xb"
		#include "xun/amestros/kernel/firmware.xb"
		#include "xun/amestros/kernel/string.xb"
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
	m.BootDisk(binary, out.binary.size);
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
	const U16 first = m.Peek(out.binary.size + 4).u;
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

CC0_UTEST_BEGIN(keyboard_receiver_full)
{
	class Receiver : public Device {
	public:
		Receiver() : Device("keyboard test", 0) {}
		using Device::Ack;
		using Device::Peek;
	};
	Receiver receiver;
	Keyboard kb;
	Device::Connect(kb, receiver);
	receiver.PowerOn();
	kb.PowerOn();
	while (!receiver.IsEmpty()) {
		receiver.Ack();
	}
	unsigned queued = 0;
	while (!receiver.IsFull() && queued < 1024) {
		receiver.Input(Device::Packet{});
		++queued;
	}
	CC0_UTEST_ASSERT(receiver.IsFull(), ==, true);
	kb.SetActive(Keyboard::KB_Z);
	kb.Cycle();
	kb.SetInactive(Keyboard::KB_Z);
	for (unsigned i = 0; i < queued; ++i) {
		receiver.Ack();
	}
	kb.Cycle();
	CC0_UTEST_ASSERT(receiver.IsEmpty(), ==, false);
	const auto packet = receiver.Peek();
	CC0_UTEST_ASSERT(packet.header[Device::Packet::HEADER_SIZE], ==, 4);
	CC0_UTEST_ASSERT(packet.payload[0], ==, Keyboard::KB_Z);
	CC0_UTEST_ASSERT(packet.payload[1], ==, 1);
	CC0_UTEST_ASSERT(packet.payload[2], ==, Keyboard::KB_Z);
	CC0_UTEST_ASSERT(packet.payload[3], ==, 0);
}
CC0_UTEST_END(keyboard_receiver_full, false)

CC0_UTEST_BEGIN(monitor_clear_has_no_metadata_side_effect)
{
	Monitor monitor;
	monitor.PowerOn();
	Device::Packet metadata = {};
	metadata.header[Device::Packet::HEADER_TYPE] = Monitor::MSG_TXTMODE_LOADFONTMETA;
	metadata.header[Device::Packet::HEADER_SIZE] = 8;
	metadata.payload[0] = 6;
	metadata.payload[1] = 8;
	metadata.payload[2] = 1;
	metadata.payload[3] = 95;
	metadata.payload[4] = 33;
	metadata.payload[5] = 126;
	metadata.payload[6] = 8;
	metadata.payload[7] = 8;
	monitor.Input(metadata);
	monitor.Run(1000);
	Device::Packet clear = {};
	clear.header[Device::Packet::HEADER_TYPE] = Monitor::MSG_TXTMODE_CLEAR;
	clear.header[Device::Packet::HEADER_SIZE] = 0;
	monitor.Input(clear);
	monitor.Run(1000);
	CC0_UTEST_ASSERT(monitor.IsPoweredOn(), ==, true);
}
CC0_UTEST_END(monitor_clear_has_no_metadata_side_effect, false)
