#include "tests.h"
#include "../hw/xkb.h"
#include "../hw/xout.h"

CC0_UTEST_BEGIN(dev_keyboard_receiver_full)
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
CC0_UTEST_END(dev_keyboard_receiver_full, false)
