//
// Copyright (C) 2013-2018 University of Amsterdam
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
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

#ifndef COLUMNREFCLASSIFIER_H
#define COLUMNREFCLASSIFIER_H

#include <QSet>
#include <QString>
#include <QStringList>

/// What an identifier token in R code turned out to be, per the same oracles the run uses.
enum class ColumnRefKind
{
	None,				///< not a column reference at all (plain R identifier, function call, ...)
	OwnName,			///< a bare column of the context namespace (optionally with a ".type" delivery suffix)
	QualifiedChain,		///< an extended bare-name chain ("DS.F.Col", "DS.Col", "F.Col", masks ".logical", "Row" forms)
	EncodedToken		///< a strict-decode-table token ("JASPColumn_D<ds>_F<f>_<i>_Encoded...")
};

/// Classifies identifier tokens of the R code view as column references, using EXACTLY the two
/// oracles the engine resolves references with, so "what highlights" == "what resolves":
///
///  1. Workspace::referenceChainCatalog(contextFilterId): the catalog of the extended bare-name
///     grammar (workspace.h). The engine's encode scan matches its chain keys longest-first as
///     whole keys, so for a whole token exact set membership against those keys IS the
///     resolution rule - no re-parsing, which also keeps column/dataset names containing dots
///     correct by construction.
///  2. ColumnEncoder::shouldDecode: the ONE process-global strict decode table (encoded tokens
///     that flow through stored/serialized code).
///  3. The context namespace's bare column names (the provider's VariableNames list), with the
///     delivery-type suffixes the mint accepts ("Col.scale" etc.) stripped before the check -
///     the same acceptance the engine's own-namespace encode() has.
///
/// Everything unresolvable stays None: no false hits on "as.numeric" and friends, because R
/// identifiers with dots are legion and only membership decides.
///
/// The classify() lookups are pure hash/set/map hits; the expensive part (building the chain
/// set from the live workspace) happens once per refresh(), not per token or per line. The
/// highlighter refreshes on the VariableInfo change signals plus a cheap shown-filter check.
class ColumnRefClassifier
{
public:
	/// Rebuild the lookup state. `contextFilterId` selects the reference catalog's context
	/// (-1 = none: no bare "Row" and short forms ride the datasets' default filters);
	/// `ownColumnNames` is the context namespace's bare column list (the provider's
	/// VariableNames), kept as a set for O(1) hits.
	void refresh(int contextFilterId, const QStringList & ownColumnNames);

	/// Pure classification of one token (backticks are stripped first, like the R code view's
	/// other passes). Never touches the workspace: only the cached chain set, the strict
	/// decode table and the cached own-name set.
	ColumnRefKind classify(const QString & token) const;

	bool	isValid() const				{ return _refreshed; }
	int		contextFilterId() const		{ return _contextFilterId; }

	/// `` `name` `` -> `name`; also the exact match for a plain token (no-op).
	static QString stripBackticks(const QString & token);

	/// Strips ONE delivery-type suffix (".scale", ".ordinal", ... - the mint's variant set)
	/// from a bare name; returns the input unchanged when no suffix is present.
	static QString stripTypeSuffix(const QString & name);

private:
	QSet<QString>	_chains;			///< referenceChainCatalog chains, hashed
	QSet<QString>	_ownNames;			///< bare names of the context namespace, hashed
	int				_contextFilterId	= -1;
	bool			_refreshed			= false;
};

#endif // COLUMNREFCLASSIFIER_H
