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

#ifndef JASPDOUBLEVALIDATOR_H
#define JASPDOUBLEVALIDATOR_H

#include <QDoubleValidator>
#include "jaspcontrol.h"
#include "log.h"

/// 
/// This is used in QML to verify whether entered numbers in `DoubleField` are correct accordin to the desired settings.
///
class JASPDoubleValidator : public QDoubleValidator
{
	Q_OBJECT
	QML_ELEMENT

	Q_PROPERTY(JASPControl::Inclusive inclusive READ inclusive	WRITE setInclusive	NOTIFY inclusiveChanged	)
	Q_PROPERTY(bool relaxDecimals READ relaxDecimals WRITE setRelaxDecimals NOTIFY relaxDecimalsChanged)

public:
	JASPDoubleValidator (QObject* parent = nullptr) : QDoubleValidator(parent) {}

	QValidator::State	validate(QString& s, int& pos) const override;
	/// QDoubleValidator::fixup (Qt >= 6.3) silently rounds a rejected value to the allowed decimals when the control loses the focus,
	/// but only if the text parses in the validator's (system) locale. That hides the error the TextField must show and makes the
	/// behaviour depend on the user's locale, so a rejected value is never changed here.
	void				fixup(QString &) const override {}

	Q_INVOKABLE QString	validationMessage(const QString& fieldName);

	GENERIC_SET_FUNCTION(Inclusive, _inclusive, inclusiveChanged, JASPControl::Inclusive)

	JASPControl::Inclusive inclusive() { return _inclusive; }

	bool relaxDecimals() const { return _relaxDecimals; }
	void setRelaxDecimals(bool r) { if (_relaxDecimals != r) { _relaxDecimals = r; emit relaxDecimalsChanged(); } }

signals:
	void inclusiveChanged();
	void relaxDecimalsChanged();

protected:
	JASPControl::Inclusive	_inclusive = JASPControl::Inclusive::MinMax;

private:
	bool	_isInf(double value);
	/// When true, the decimals property is not enforced. This is only used when the values are not typed in by a user, but set programmatically (via the AI/RPC interface).
	bool	_relaxDecimals = false;
};

#endif // JASPDOUBLEVALIDATOR_H
