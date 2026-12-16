#ifndef SCHEMEHANDLERUTILS_H
#define SCHEMEHANDLERUTILS_H

#include <QDir>
#include <QFileInfo>
#include <QString>
#include <QStringList>

///
/// Shared containment checks for the WebEngine scheme handlers (jaspPersona/plot/img).
/// These handlers serve local files to the results and chat webviews, which also render
/// remote/AI content: a URL like "jaspPersona:../../../etc/passwd" must never escape the
/// root it belongs to, and neither must a symlink planted under that root. Substring
/// checks on the URL ("contains .png") are not path validation - the resolved location
/// is what counts.
namespace SchemeHandlerUtils
{
///Returns the cleaned+resolved path of `relative` under `root`, or "" when it escapes
///the root (lexically via "../", or via a symlink for an existing target). Does not
///require the file to exist: callers distinguish containment-failure (invalid) from
///absence (not found) themselves.
inline QString containedPathUnderRoot(const QString & root, const QString & relative)
{
	const QString rootCanon = QFileInfo(root).canonicalFilePath();
	if(rootCanon.isEmpty())
		return "";

	const QString cleaned = QDir::cleanPath(QDir(root).absoluteFilePath(relative));

	//Lexical containment first: rejects "../" traversal even for not-yet-existing files.
	if(cleaned != rootCanon && !cleaned.startsWith(rootCanon + '/'))
		return "";

	//If the target exists, its resolved location must stay inside as well (symlink escape).
	const QString resolved = QFileInfo(cleaned).canonicalFilePath();
	if(resolved.isEmpty())
		return cleaned;

	return resolved == rootCanon || resolved.startsWith(rootCanon + '/') ? resolved : QString();
}

///True only when the resolved path really ends with one of the extensions (case-
///insensitive, on the resolved path - not on the raw URL).
inline bool endsWithAny(const QString & resolved, const QStringList & extensions)
{
	for(const QString & extension : extensions)
		if(resolved.endsWith(extension, Qt::CaseInsensitive))
			return true;
	return false;
}
}

#endif // SCHEMEHANDLERUTILS_H
