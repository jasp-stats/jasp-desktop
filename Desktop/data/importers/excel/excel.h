//
// Copyright (C) 2013-2024 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#ifndef EXCEL_H
#define EXCEL_H

#include <string>
#include <vector>
#include <stdint.h>

#include <QCoreApplication>
#include <freexl.h>

class Excel
{
	Q_DECLARE_TR_FUNCTIONS(Excel)
public:
	explicit Excel(const std::string &path);
	~Excel();

	Excel(const Excel &) = delete;
	Excel &operator=(const Excel &) = delete;

	void		open();
	void		close();

	void		openWorkbook();
	void		selectActiveWorksheet();
	void		getWorksheetDimensions(uint32_t &rows, uint16_t &cols);
	void		getCellValue(uint32_t &row, uint16_t &col, std::string &cellValue);
	
	uint16_t	countCols();

	const std::string &snapshotPath() const { return _snapshotPath; }

	/// Test-only hooks to override the retry backoff delays (default: 100, 250, 500, 1000, 2000 ms).
	static void setRetryDelaysMsForTesting(const std::vector<int> &delaysMs);
	static void resetRetryDelaysMsForTesting();

private:
	void		removeSnapshot() noexcept;
	bool		trySnapshotFile(bool isXlsx, std::string &errorOut, bool &retryableOut);

	long		_fileSize		= 0;
	long		_filePosition	= 0;
	uint16_t	_numCols		= 0;

	std::string		_path;
	std::string		_snapshotPath;
	std::string		_snapshotDir;
	const void		*_handle	= nullptr;
};

#endif // EXCEL_H
