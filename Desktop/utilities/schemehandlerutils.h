//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//
#ifndef SCHEMEHANDLERUTILS_H
#define SCHEMEHANDLERUTILS_H

#include <QDir>
#include <QFileInfo>
#include <QString>
#include <QStringList>
#include <QUrl>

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

	//Build the path on the resolved root: when the root itself is reached through a symlink (/var on macOS),
	//a path built on the unresolved root would never start with rootCanon.
	const QString cleaned = QDir::cleanPath(QDir(rootCanon).absoluteFilePath(relative));

	//Lexical containment first: rejects "../" traversal even for not-yet-existing files.
	if(cleaned != rootCanon && !cleaned.startsWith(rootCanon + '/'))
		return "";

	//If the target exists, its resolved location must stay inside as well (symlink escape).
	const QString resolved = QFileInfo(cleaned).canonicalFilePath();
	if(resolved.isEmpty())
		return cleaned;

	return resolved == rootCanon || resolved.startsWith(rootCanon + '/') ? resolved : QString();
}

///The path a url asks for, relative to the root of its handler: without the slashes of "plot://resources/0/plot.png",
///because containedPathUnderRoot refuses "//resources/0/plot.png" as an absolute path.
inline QString relativePathOfUrl(const QUrl & url)
{
	QString path = url.toString(QUrl::RemoveScheme | QUrl::RemoveQuery);

	while(path.startsWith('/'))
		path.remove(0, 1);

	return path;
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
