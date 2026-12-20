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
// along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#ifndef FUZZYSEARCH_H
#define FUZZYSEARCH_H

#include <QString>
#include <QStringList>
#include <QVariantList>
#include <QVariantMap>
#include <QVector>

/// One shared, case-insensitive fuzzy subsequence matcher for the whole application.
///
/// A query matches when all of its characters appear in the candidate in order, not necessarily
/// adjacent ("cn" matches "contNormal"). The returned positions are the indices in the candidate,
/// so callers can bold them. A one-character query returns every occurrence of that character.
///
/// C++ callers use positions()/matches() directly; QML uses qmlUtils.fuzzyMatches().
class FuzzySearch
{
public:
	///Character indices in \p text that form the subsequence \p query; empty when there is no match.
	static QVector<int> positions(const QString & text, const QString & query, bool allSingleCharOccurrences = true)
	{
		QVector<int> result;

		if(query.isEmpty())
			return result;

		int at = 0;

		for(QChar queryChar : query)
		{
			while(at < text.size() && text.at(at).toCaseFolded() != queryChar.toCaseFolded())
				at++;

			if(at >= text.size())
				return {};

			result.append(at);
			at++;
		}

		if(allSingleCharOccurrences && query.size() == 1)
		{
			result.clear();

			for(int i = 0; i < text.size(); i++)
				if(text.at(i).toCaseFolded() == query.at(0).toCaseFolded())
					result.append(i);
		}

		return result;
	}

	///All candidates that fuzzy-match \p query, as maps { index, text, positions }.
	static QVariantList matches(const QStringList & candidates, const QString & query, int maxResults = 50)
	{
		QVariantList found;

		if(query.isEmpty() || maxResults == 0)
			return found;

		for(int i = 0; i < candidates.size(); i++)
		{
			if(maxResults > 0 && found.size() >= maxResults)
				break;

			const QVector<int> positions = FuzzySearch::positions(candidates.at(i), query);

			if(positions.isEmpty())
				continue;

			QVariantList positionList;
			for(int position : positions)
				positionList.append(position);

			QVariantMap entry;
			entry.insert("index",		i);
			entry.insert("text",		candidates.at(i));
			entry.insert("positions",	positionList);

			found.append(entry);
		}

		return found;
	}
};

#endif // FUZZYSEARCH_H
