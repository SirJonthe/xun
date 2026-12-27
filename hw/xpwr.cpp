#include "xhwids.h"
#include "xpwr.h"

void PowerControlUnit::DoPowerOn( void )
{
	SetExternalState(0, 1, Device::STATE_TIMER_FOREVER);
}

bool PowerControlUnit::HandlePacket(const Device::Packet &msg)
{
	Device *target = m_target ? m_target : GetConnectedDevice();
	switch (msg.header[Device::Packet::HEADER_TYPE]) {
	case TYPE_OFF:
		if (target != NULL) {
			target->PowerOff();
		}
		return true;
	case TYPE_CYCLE:
		if (target != NULL) {
			target->PowerCycle();
		}
		return true;
	}
	return Device::HandlePacket(msg);
}

PowerControlUnit::PowerControlUnit(Device *target) : Device("XERXES(tm) Power Control Unit", XHWID_PWR), m_target(target)
{
	SetCyclesPerSecond(0);
}
