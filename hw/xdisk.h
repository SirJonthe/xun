#ifndef XDISK_H
#define XDISK_H

#include <string>
#include <list>

#include "../xdev.h"
#include "../xarch.h"

/// @brief Holds data.
class Disk
{
private:
	XWORD    *m_data; // The data, addressed as XUN words.
	uint32_t  m_size; // The number of words in the data array.

public:
	/// @brief Initializes a Disk.
	/// @param size The number of XUN words in the data storage.
	explicit Disk(uint32_t size);

	/// @brief Cleans up used resources.
	~Disk( void );

	/// @brief Reads from the data storage and returns the data read.
	/// @param i The memory location to read from.
	/// @return The XUN word that was read.
	XWORD Read(Addr32 i);

	bool TryRead(Addr32 i, XWORD &data) const;

	/// @brief Writes data to the data storage.
	/// @param i The memory location to write to.
	/// @param data The data to write to the speficied memory location.
	void Write(Addr32 i, XWORD data);

	bool TryWrite(Addr32 i, XWORD data);

	/// @brief Returns the capacity of the disk in XUN words.
	/// @return The capacity of the disk in XUN words.
	uint32_t GetCapacity( void ) const;

	/// @brief Return the raw data array of the disk.
	/// @return The raw data array of the disk.
	XWORD *GetData( void );

	/// @brief Return the raw data array of the disk.
	/// @return The raw data array of the disk.
	const XWORD *GetData( void ) const;
};

/// @brief Represents a device that can store data persistently.
class DiskReader : public Device
{
public:
	enum {
		MSG_TYPE_READ  = 0xf00d,
		MSG_TYPE_WRITE = 0xfeed,
		MSG_TYPE_INFO  = 0xbead
	};
	enum ErrorCode {
		ERROR_NONE       = 0,
		ERROR_NO_MEDIA   = 1,
		ERROR_BAD_PACKET = 2,
		ERROR_BOUNDS     = 3
	};

private:
	Disk *m_attachment; // The disk attachment that can be read from and written to.

protected:
	/// @brief Overloads the built-in HandlePacket with rules for how to handle incoming packets of certain types.
	/// @param msg The message.
	/// @return True if the package was recognized and was handled properly.
	bool HandlePacket(const Device::Packet &msg) override;

public:
	/// @brief Initializes a DiskReader instance.
	DiskReader( void );

	/// @brief Reads from the data storage and returns the data read.
	/// @param i The memory location to read from.
	/// @return The XUN word that was read.
	XWORD Read(Addr32 i);
	bool TryRead(Addr32 i, XWORD &data) const;

	/// @brief Writes data to the data storage.
	/// @param i The memory location to write to.
	/// @param data The data to write to the speficied memory location.
	void Write(Addr32 i, XWORD data);
	bool TryWrite(Addr32 i, XWORD data);

	/// @brief Determines if there is an attachment in this reader.
	/// @return True if there is an attachment.
	bool HasAttachment( void ) const;

	/// @brief Attaches a disk. Fails if there is already 
	/// @param disk The disk to attach.
	/// @return True if the disk was successfully attached. False if there was already another disk attached.
	bool Attach(Disk *disk);

	/// @brief Ejects the attached disk.
	void Eject( void );

	/// @brief Returns the capacity of the attached disk in words.
	/// @return The capacity of the attached disk in words.
	uint32_t GetCapacity( void ) const;

private:
	void SendError(const Device::Packet &request, U16 code, Addr32 location, U16 count);
};

#endif // XDISK_H
