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

#include "columnrefclassifier.h"
#include "columnencoder.h"
#include "workspace.h"

// The delivery-type suffixes a bare name may carry, exactly the mint's variant set
// (ColumnEncoder::_typedVariants) - the same acceptance encode() has for "name.type".
static const QStringList typeSuffixes = {
	"scale", "ordinal", "nominal", "currency", "date", "datetime"
};

QString ColumnRefClassifier::stripBackticks(const QString & token)
{
	if(token.size() >= 2 && token.startsWith('`') && token.endsWith('`'))
		return token.mid(1, token.size() - 2);
	return token;
}

QString ColumnRefClassifier::stripTypeSuffix(const QString & name)
{
	for(const QString & suffix : typeSuffixes)
	{
		const QString dotted = "." + suffix;
		if(name.endsWith(dotted) && name.size() > dotted.size())
			return name.left(name.size() - dotted.size());
	}
	return name;
}

void ColumnRefClassifier::refresh(int contextFilterId, const QStringList & ownColumnNames)
{
	_chains.clear();
	_ownNames = QSet<QString>(ownColumnNames.begin(), ownColumnNames.end());
	_contextFilterId = contextFilterId;

	// The catalog is built live from the workspace (the no-caching landmine documented on
	// referenceChainCatalog) - that cost is exactly why this cache exists: once per refresh,
	// never per token or per highlighted line.
	if(Workspace * ws = Workspace::singleton())
		for(const WorkspaceChainReference & ref : ws->referenceChainCatalog(contextFilterId))
			_chains.insert(tq(ref.chain));

	_refreshed = true;
}

ColumnRefKind ColumnRefClassifier::classify(const QString & token) const
{
	const QString t = stripBackticks(token);

	if(t.isEmpty())
		return ColumnRefKind::None;

	// 1. Extended bare-name chains: exact membership against the same keys the engine's
	//    encode scan matches (columns win conflicts there, and the catalog already suppressed
	//    the shadowed pseudo chains).
	if(_chains.contains(t))
		return ColumnRefKind::QualifiedChain;

	// 2. Encoded tokens: the strict process-global decode table, unknown stays raw.
	if(ColumnEncoder::shouldDecode(t.toStdString()))
		return ColumnRefKind::EncodedToken;

	// 3. The context namespace's bare names, with or without a delivery-type suffix.
	if(_ownNames.contains(t))
		return ColumnRefKind::OwnName;

	const QString bare = stripTypeSuffix(t);
	if(bare != t && _ownNames.contains(bare))
		return ColumnRefKind::OwnName;

	return ColumnRefKind::None;
}
