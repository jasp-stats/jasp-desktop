#ifndef ATOMICREPLACE_H
#define ATOMICREPLACE_H

#include <QString>
#include <filesystem>
#include <system_error>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif

/// Atomically replaces target by source, as Excel and OneDrive do when they save.
/// Returns an empty string on success, otherwise a description of the error.
///
/// Windows refuses the replacement while anything has one of the two files open, if only for a moment:
/// a virus scanner or indexer looking at the file that was just created, or a file watcher reading its
/// attributes. Programs that save this way try again, so do that here too, for a limited time.
inline QString atomicReplace(const QString & source, const QString & target)
{
#ifdef _WIN32
	const std::wstring	from	= source.toStdWString(),
						to		= target.toStdWString();

	const int	maxAttempts	= 100,
				delayMs		= 50;
	DWORD		error		= ERROR_SUCCESS;

	for (int attempt = 0; attempt < maxAttempts; ++attempt)
	{
		if (attempt > 0)
			Sleep(delayMs);

		if (MoveFileExW(from.c_str(), to.c_str(), MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH))
			return QString();

		error = GetLastError();
		if (error != ERROR_ACCESS_DENIED && error != ERROR_SHARING_VIOLATION && error != ERROR_LOCK_VIOLATION)
			break;
	}

	return QString("Could not replace %1 by %2: Windows error %3").arg(target, source).arg(error);
#else
	std::error_code ec;
	std::filesystem::rename(source.toStdString(), target.toStdString(), ec);
	return !ec ? QString() : QString("Could not replace %1 by %2: %3").arg(target, source, QString::fromStdString(ec.message()));
#endif
}

#endif // ATOMICREPLACE_H
