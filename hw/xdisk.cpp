#include <map>
#include "xhwids.h"
#include "xdisk.h"

Disk::Disk(uint32_t capacity) : m_data(new XWORD[capacity]), m_size(capacity)
{}

Disk::~Disk( void )
{
	delete [] m_data;
	m_size = 0;
}

XWORD Disk::Read(Addr32 i)
{
	XWORD data = {};
	TryRead(i, data);
	return data;
}

bool Disk::TryRead(Addr32 i, XWORD &data) const
{
	if (i.Flat() >= m_size) {
		return false;
	}
	data = m_data[i.Flat()];
	return true;
}

void Disk::Write(Addr32 i, XWORD data)
{
	TryWrite(i, data);
}

bool Disk::TryWrite(Addr32 i, XWORD data)
{
	if (i.Flat() >= m_size) {
		return false;
	}
	m_data[i.Flat()] = data;
	return true;
}

uint32_t Disk::GetCapacity( void ) const
{
	return m_size;
}

XWORD *Disk::GetData( void )
{
	return m_data;
}

const XWORD *Disk::GetData( void ) const
{
	return m_data;
}

bool DiskReader::HandlePacket(const Device::Packet &msg) 
{
	const U16 size = msg.header[Packet::HEADER_SIZE];
	switch (msg.header[Packet::HEADER_TYPE]) {
		case Packet::TYPE_ERR:
		case Packet::TYPE_CONNECT:
		case Packet::TYPE_DISCONNECT:
		case Packet::TYPE_PING:
		case Packet::TYPE_PONG:
		case Packet::TYPE_DATA:
			return true;
		case MSG_TYPE_READ:
			SetExternalState(0, 1, 16);
			if (size != 3) {
				SendError(msg, ERROR_BAD_PACKET, Addr32{0, 0}, 0);
				return true;
			}
			{
				const Addr32 loc = { msg.payload[0], msg.payload[1] };
				const U16 count = msg.payload[2];
				if (!HasAttachment()) {
					SendError(msg, ERROR_NO_MEDIA, loc, count);
				} else if (count > Packet::PAYLOAD_WORD_CAP ||
				           loc.Flat() > GetCapacity() ||
				           uint32_t(count) > GetCapacity() - loc.Flat()) {
					SendError(msg, ERROR_BOUNDS, loc, count);
				} else {
					Packet response = NewPacket(MSG_TYPE_READ);
					response.header[Packet::HEADER_MID] = msg.header[Packet::HEADER_MID];
					for (U16 i = 0; i < count; ++i) {
						XWORD value = {};
						const uint32_t address = loc.Flat() + i;
						m_attachment->TryRead(Addr32{U16(address >> 16), U16(address)}, value);
						response.payload[i] = value.u;
					}
					response.header[Packet::HEADER_SIZE] = count;
					Output(response);
				}
			}
			return true;
		case MSG_TYPE_WRITE:
			SetExternalState(0, 1, 16);
			if (size < 3) {
				SendError(msg, ERROR_BAD_PACKET, Addr32{0, 0}, 0);
				return true;
			}
			{
				const Addr32 loc = { msg.payload[0], msg.payload[1] };
				const U16 count = msg.payload[2];
				if (count != size - 3) {
					SendError(msg, ERROR_BAD_PACKET, loc, count);
				} else if (!HasAttachment()) {
					SendError(msg, ERROR_NO_MEDIA, loc, count);
				} else if (count > Packet::PAYLOAD_WORD_CAP - 3 ||
				           loc.Flat() > GetCapacity() ||
				           uint32_t(count) > GetCapacity() - loc.Flat()) {
					SendError(msg, ERROR_BOUNDS, loc, count);
				} else {
					for (U16 i = 0; i < count; ++i) {
						const uint32_t address = loc.Flat() + i;
						m_attachment->TryWrite(Addr32{U16(address >> 16), U16(address)}, XWORD{msg.payload[i + 3]});
					}
					Packet response = NewPacket(MSG_TYPE_WRITE);
					response.header[Packet::HEADER_MID] = msg.header[Packet::HEADER_MID];
					response.payload[0] = msg.payload[0];
					response.payload[1] = msg.payload[1];
					response.payload[2] = count;
					response.header[Packet::HEADER_SIZE] = 3;
					Output(response);
				}
			}
			return true;
		case MSG_TYPE_INFO:
			{
				SetExternalState(0, 1, 16);
				Packet response = NewPacket(MSG_TYPE_INFO);
				response.payload[0] = HasAttachment();
				response.payload[1] = (GetCapacity() >> 16) & 0xffff;
				response.payload[2] = GetCapacity() & 0xffff;
				response.header[Packet::HEADER_SIZE] = 3;
				Output(response);
			}
			return true;
	}
	return false;
}

DiskReader::DiskReader( void ) : Device("XERXES(tm) Data Disk Reader", XHWID_DISK), m_attachment(nullptr)
{
	SetCyclesPerSecond(0);
}

XWORD DiskReader::Read(Addr32 i)
{
	return HasAttachment() ? m_attachment->Read(i) : XWORD{0};
}

bool DiskReader::TryRead(Addr32 i, XWORD &data) const
{
	return HasAttachment() && m_attachment->TryRead(i, data);
}

void DiskReader::Write(Addr32 i, XWORD data)
{
	if (HasAttachment()) {
		m_attachment->Write(i, data);
	}
}

bool DiskReader::TryWrite(Addr32 i, XWORD data)
{
	return HasAttachment() && m_attachment->TryWrite(i, data);
}

bool DiskReader::HasAttachment( void ) const
{
	return m_attachment != nullptr;
}

bool DiskReader::Attach(Disk *disk)
{
	if (HasAttachment()) {
		return false;
	}
	m_attachment = disk;
	return true;
}

void DiskReader::Eject( void )
{
	m_attachment = nullptr;
}

uint32_t DiskReader::GetCapacity( void ) const
{
	return HasAttachment() ? m_attachment->GetCapacity() : 0;
}

void DiskReader::SendError(const Device::Packet &request, U16 code, Addr32 location, U16 count)
{
	SetDeviceError(code);
	Error("Disk request rejected");
	Packet response = NewPacket(Packet::TYPE_ERR);
	response.header[Packet::HEADER_MID] = request.header[Packet::HEADER_MID];
	response.payload[0] = code;
	response.payload[1] = request.header[Packet::HEADER_TYPE];
	response.payload[2] = request.header[Packet::HEADER_MID];
	response.payload[3] = location.bank;
	response.payload[4] = location.loc;
	response.payload[5] = count;
	response.header[Packet::HEADER_SIZE] = 6;
	Output(response);
}
