#ifndef XUN_H
#define XUN_H

#include <vector>

#include "xarch.h"
#include "xis.h"
#include "xdev.h"
#include "hw/xdisk.h"
#include "hw/xpwr.h"
#include "hw/xtty.h"

/// @brief A programmable computer.
/// @note Use XASM or XB to generate binaries of custom software.
/// @sa xb
/// @sa xasm
class Computer : public Device
{
public:
	static constexpr uint32_t NUM_PORTS = 16; // The number of I/O ports on the computer.

private:
	/// @brief An I/O port with its own input buffer.
	class IOPort : public Device
	{
		friend class Computer;

	private:
		Computer *m_comp;

	protected:
		void DoInput( void ) override;

	public:
		/// @brief Constructs an IOPort object.
		IOPort(Computer *comp);
	};

	/// @brief Returns the port at the given index.
	/// @param index The port index.
	/// @return The port at the given index.
	/// @note Returns NULL if the index is out of the valid bounds.
	IOPort *GetPort(U16 index);

	/// @brief Returns the port at the given index.
	/// @param index The port index.
	/// @return The port at the given index.
	/// @note Returns NULL if the index is out of the valid bounds.
	const IOPort *GetPort(U16 index) const;

	/// @brief Flips the error register flag as indicated by the error code.
	/// @param code The error code.
	void SetError(U16 code);

	/// @brief Unflips the error register flag as indicated by the error code.
	/// @param code The error code.
	void ClearError(U16 code);

	/// @brief Puts a message on the queue of the device at the other end of a given port.
	/// @param port_index The index of the port.
	/// @param header_addr The pointer to the location in memory holding the packet header data.
	/// @param data_addr The pointer to the location in memory holding the payload data.
	/// @note If the queue is full then the message will be dropped.
	/// @note If the port index does not exist, sets the error flag.
	void Output(U16 port_index, U16 header_addr, U16 data_addr);

	/// @brief Consumes the top message from the given port.
	/// @param port_index The port index.
	/// @note If the port index does not exist, sets the error flag.
	void Ack(U16 port_index);

	/// @brief Peeks at the top message without consuming it from the port queue.
	/// @param port_index The port index.
	/// @param header_addr The pointer to the location in memory to store the packet header data.
	/// @param data_addr The pointer to the location in memory to store the payload data.
	/// @warning Make sure there are messages to peek. If there is not, garbage data will be displayed.
	/// @note If the port index does not exist, sets the error flag.
	void Peek(U16 port_index, U16 header_addr, U16 data_addr);

	/// @brief Checks if the queue is full and can take no more messages.
	/// @param port_index The index of the port to 
	/// @return True if the queue is full.
	/// @note If the port index does not exist, sets the error flag.
	bool IsFull(U16 port_index);

	/// @brief Checks if the queue is empty.
	/// @param port_index The index of the port to 
	/// @return True if the queue is empty.
	/// @note If the port index does not exist, sets the error flag.
	bool IsEmpty(U16 port_index);

private:
	XWORD
		// Offset pointers.
		A,   // Offset pointer to the start of the program (access labels).
		B,   // Offset pointer to the start of the stack in a program (access global variables).
		C,   // Offset pointer to the start of the stack in a local function (access local variables).
		
		// Main pointers
		SP,  // Stack Pointer. Absolute.
		IP,  // Instruction Pointer. Absolute. Stored addresses are relative however, so need to be adjusted IP = addr + A for global binary labels, IP = addr + B for global stack labels, IP = addr + C for local stack labels.

		// Instruction registers
		I, // The currently executing instruction.

		// I/O registers
		P, // Port selector. I/O instructions target this port number.
		
		// Error registers
		ERR; // Error register.
	static constexpr uint32_t ROM_SIZE = 4096;    // The size, in words of the ROM.
	static XWORD              ROM[ROM_SIZE];      // BIOS lives here. At boot, the BIOS is flashed over to RAM.
	XWORD                     RAM[MEM_SIZE_MAX];  // The internal working memory of the computer. Non-persistent.
	DiskReader                m_internal_reader;  // Built-in, small persistent memory bank.
	PowerControlUnit          m_PCU{this};        // Controls the computer, not just its I/O port.
	Teleprinter               m_tty;              // A teleprinter that can output text to the host terminal.
	DiskReader                m_external_reader;  // An external disk reader that the user can put a disk into.
	Disk                      m_storage;          // The on-board persistent storage (automatically inserted in the internal reader on boot).
	IOPort                    m_ports[NUM_PORTS]; // The I/O ports of the computer.
	bool                      m_debug;            // Indicates if the machine is in debug mode. We do some additional safe-guarding like emitting HALTs in all unused memory slots.
	std::vector<XWORD>        m_boot_image;

	void LoadBootImage( void );

protected:
	/// @brief Turns the power off.
	/// @note Not in use.
	void DoPowerOff( void ) override;

	/// @brief Turns the power on.
	/// @note Not in use.
	void DoPowerOn( void ) override;

	/// @brief Executes a single cycle on the machine.
	void DoCycle( void ) override;

public:
	/// @brief Constructs a new Computer object.
	/// @param debug Sets debug mode where memory is not cleared on power off, and HALT instructions are emitted when loading a binary from disk.
	explicit Computer(bool debug = false);

	/// @brief Copies a Computer object.
	/// @param NA The object to copy.
	Computer(const Computer&) = default;

	/// @brief Copies a Computer object.
	/// @param NA The object to copy.
	/// @return Self.
	Computer &operator=(const Computer&) = default;

	/// @brief Loads a binary and retains a copy to reload on subsequent power cycles.
	/// @param bin The binary.
	/// @param bin_count The number of words in the binary.
	/// @note If debug mode is true, writes HALT instruction to all memory locations not occupied by the given program.
	/// @deprecated This function will be replaced by a more proper boot sequence when powering on.
	void BootDisk(const XWORD *bin, U16 bin_count);

	/// @brief Attempts to attach a disk to the external disk reader.
	/// @return True if the disk was successfully attached. False if there was already another disk attached to the external disk reader.
	bool AttachDisk(Disk &disk);

	/// @brief Ejects the current disk (if any) from the external disk reader.
	void EjectDisk( void );

	/// @brief Sets an absolute memory address to a given value.
	/// @param addr The absolute address to write.
	/// @param val The value.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	void Poke(U16 addr, XWORD val);
	
	/// @brief Sets a memory address relative to the A offset pointer to a given value.
	/// @param addr The address to write. The address is relative to the A offset pointer.
	/// @param val The value.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	void PokeA(U16 addr, XWORD val);
	
	/// @brief Sets a memory address relative to the B offset pointer to a given value.
	/// @param addr The address to write. The address is relative to the B offset pointer.
	/// @param val The value.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	void PokeB(U16 addr, XWORD val);
	
	/// @brief Sets a memory address relative to the C offset pointer to a given value.
	/// @param addr The address to write. The address is relative to the C offset pointer.
	/// @param val The value.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	void PokeC(U16 addr, XWORD val);
	
	/// @brief Sets a memory address relative to the stack pointer to a given value.
	/// @param addr The address to write. The address is relative to the stack pointer.
	/// @param val The value.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	void PokeTop(U16 addr, XWORD val);
	
	/// @brief Reads a value at a given absolute memory address.
	/// @param addr The absolute memory address to read from.
	/// @return The read memory.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	XWORD Peek(U16 addr) const;

	/// @brief Reads a value at a given memory address relative to the A offset pointer.
	/// @param addr The absolute memory address to read from. The address is relative to the A offset pointer.
	/// @return The read memory.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	XWORD PeekA(U16 addr) const;

	/// @brief Reads a value at a given memory address relative to the B offset pointer.
	/// @param addr The absolute memory address to read from. The address is relative to the B offset pointer.
	/// @return The read memory.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	XWORD PeekB(U16 addr) const;

	/// @brief Reads a value at a given memory address relative to the C offset pointer.
	/// @param addr The absolute memory address to read from. The address is relative to the C offset pointer.
	/// @return The read memory.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	XWORD PeekC(U16 addr) const;

	/// @brief Reads a value at a given memory address relative to the stack pointer.
	/// @param addr The absolute memory address to read from. The address is relative to the stack pointer.
	/// @return The read memory.
	/// @note If the write memory address is out of bounds, the address is wrapped around.
	XWORD PeekTop(U16 addr) const;

	/// @brief Checks if a given port is available to be connected.
	/// @param port The port number.
	/// @return The availability of the port. True means available.
	bool IsAvailablePort(U8 port) const;

	/// @brief Connects a device to the given port.
	/// @param device The device.
	/// @param port The port number.
	/// @note Disconnects a device currently connected to the same port.
	void Connect(Device &device, U8 port);
	
	/// @brief Disconnects a device from the given port.
	/// @param port The port number.
	void Disconnect(U8 port);

	/// @brief Gets the device connected to a specific port index.
	/// @param port The index of the port to get the connected device.
	/// @return A pointer to the connected device. Returns null if there is no connected device.
	const Device *GetDeviceAtPort(U8 port) const;

	/// @brief Returns the value of the port index register.
	/// @return The value of the port index register.
	U16 GetPortIndex( void ) const;

	/// @brief Returns the value of the instruction pointer.
	/// @return The value of the instruction pointer.
	U16 InstructionPointer( void ) const;
	
	/// @brief Returns the last executed instruction.
	/// @return The last executed instruction.
	U16 Instruction( void ) const;
	
	/// @brief Returns the value of the stack pointer.
	/// @return The value of the stack pointer.
	U16 StackPointer( void ) const;
	
	/// @brief Returns the value of the A offset pointer.
	/// @return The value of the A offset pointer.
	U16 StackOffsetA( void ) const;
	
	/// @brief Returns the value of the B offset pointer.
	/// @return The value of the B offset pointer.
	U16 StackOffsetB( void ) const;
	
	/// @brief Returns the value of the C offset pointer.
	/// @return The value of the C offset pointer.
	U16 StackOffsetC( void ) const;

	/// @brief Checks the ports if they have pending messages to be handled.
	/// @return True if there is at least one pending message on at least one port.
	bool Pending( void ) const override; // TODO: I think this is a hack... We should ideally we forwarding messages to the main computer input queue. That way we get a unified input queue that utilizes what we already have on-board.
};

#endif // XUN_H
