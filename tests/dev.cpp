#include "tests.h"
#include "../hw/xkb.h"
#include "../hw/xout.h"

CC0_UTEST_BEGIN(disk_checked_storage)
{
	Disk disk(4);
	XWORD value = {};
	CC0_UTEST_ASSERT(disk.TryWrite(Addr32{0, 3}, XWORD{0xab}), ==, true);
	CC0_UTEST_ASSERT(disk.TryRead(Addr32{0, 3}, value), ==, true);
	CC0_UTEST_ASSERT(value.u, ==, 0xab);
	CC0_UTEST_ASSERT(disk.TryRead(Addr32{0, 4}, value), ==, false);
	CC0_UTEST_ASSERT(disk.TryWrite(Addr32{0, 4}, XWORD{0xcd}), ==, false);
	CC0_UTEST_ASSERT(disk.Read(Addr32{0, 4}).u, ==, 0);
}
CC0_UTEST_END(disk_checked_storage, false)

CC0_UTEST_BEGIN(disk_reader_packets)
{
	class Receiver : public Device {
	public:
		Receiver() : Device("disk receiver", 0) {}
		using Device::Ack;
		using Device::Peek;
	};
	class Reader : public DiskReader {
	public:
		using DiskReader::HandlePacket;
	};

	Disk disk(8);
	Reader reader;
	Receiver receiver;
	Device::Connect(reader, receiver);
	reader.Attach(&disk);
	reader.PowerOn();
	receiver.PowerOn();
	while (!receiver.IsEmpty()) {
		receiver.Ack();
	}

	Device::Packet write = {};
	write.header[Device::Packet::HEADER_TYPE] = DiskReader::MSG_TYPE_WRITE;
	write.header[Device::Packet::HEADER_SIZE] = 5;
	write.header[Device::Packet::HEADER_MID] = 17;
	write.payload[0] = 0;
	write.payload[1] = 2;
	write.payload[2] = 2;
	write.payload[3] = 0xaa;
	write.payload[4] = 0xbb;
	reader.HandlePacket(write);
	CC0_UTEST_ASSERT(receiver.IsEmpty(), ==, false);
	auto response = receiver.Peek();
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_TYPE], ==, DiskReader::MSG_TYPE_WRITE);
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_MID], ==, 17);
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_SIZE], ==, 3);
	receiver.Ack();
	CC0_UTEST_ASSERT(disk.Read(Addr32{0, 2}).u, ==, 0xaa);
	CC0_UTEST_ASSERT(disk.Read(Addr32{0, 3}).u, ==, 0xbb);

	Device::Packet read = {};
	read.header[Device::Packet::HEADER_TYPE] = DiskReader::MSG_TYPE_READ;
	read.header[Device::Packet::HEADER_SIZE] = 3;
	read.header[Device::Packet::HEADER_MID] = 18;
	read.payload[0] = 0;
	read.payload[1] = 2;
	read.payload[2] = 2;
	reader.HandlePacket(read);
	response = receiver.Peek();
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_TYPE], ==, DiskReader::MSG_TYPE_READ);
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_MID], ==, 18);
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_SIZE], ==, 2);
	CC0_UTEST_ASSERT(response.payload[0], ==, 0xaa);
	CC0_UTEST_ASSERT(response.payload[1], ==, 0xbb);
	receiver.Ack();

	read.header[Device::Packet::HEADER_MID] = 19;
	read.payload[1] = 7;
	read.payload[2] = 2;
	reader.HandlePacket(read);
	response = receiver.Peek();
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_TYPE], ==, Device::Packet::TYPE_ERR);
	CC0_UTEST_ASSERT(response.header[Device::Packet::HEADER_MID], ==, 19);
	CC0_UTEST_ASSERT(response.payload[0], ==, DiskReader::ERROR_BOUNDS);
	CC0_UTEST_ASSERT(response.payload[2], ==, 19);
	CC0_UTEST_ASSERT(reader.GetDeviceError() & (1 << DiskReader::ERROR_BOUNDS), !=, 0);
}
CC0_UTEST_END(disk_reader_packets, false)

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
