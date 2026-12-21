#include "actionbuttons.h"
#include <QObject>
#include <QtQml>
#include <algorithm>
#include "log.h"
#include "jasptheme.h"
#include "utilities/settings.h"

ActionButtons::ActionButtons(QObject *parent) : QAbstractListModel (parent)
{
	loadButtonData();

	for(size_t i=0; i<_data.size(); i++)
		_opToIndex[_data[i].operation] = i;

	qmlRegisterUncreatableType<ActionButtons>("FileOperation",1,0,"FileOperation","Impossible create a FileOperation Object");

	connect(this, &ActionButtons::buttonClicked, this, &ActionButtons::setSelectedAction);
}

void ActionButtons::loadButtonData()
{
	_width = 0;
	
	_data = 
	{
		{FileOperation::New,			tr("New"),				true,	{}																																				},
		{FileOperation::Open,			tr("Open"),				true,	{ResourceButtons::Computer, ResourceButtons::AutoSaves, ResourceButtons::OSF, ResourceButtons::Database, ResourceButtons::RecentFiles,	ResourceButtons::DataLibrary }		},
		{FileOperation::Save,			tr("Save"),				false,	{}																																				},
		{FileOperation::SaveAs,			tr("Save As"),			false,	{ResourceButtons::Computer, ResourceButtons::OSF }																								},
		{FileOperation::ExportResults,	tr("Export Results"),	false,	{ResourceButtons::Computer, ResourceButtons::OSF }																								},
		{FileOperation::ExportData,		tr("Export Data"),		false,	{ResourceButtons::Computer, ResourceButtons::OSF }																								},
		{FileOperation::SyncData,		tr("Sync Data"),		false,	{ResourceButtons::Computer, ResourceButtons::OSF, ResourceButtons::Database, ResourceButtons::CurrentFile, ResourceButtons::Batch}										},
		{FileOperation::Close,			tr("Close"),			false,	{}																																				},
		{FileOperation::Preferences,	tr("Preferences"),		true,	{ResourceButtons::PrefsData, ResourceButtons::PrefsResults, ResourceButtons::PrefsUI, ResourceButtons::PrefsAdvanced, ResourceButtons::PrefsAI}							},
		{FileOperation::Contact,		tr("Contact"),			true,	{}																																				},
#ifndef PRO		
		{FileOperation::Community,		tr("Community"),		true,	{}																																				},
#endif
		{FileOperation::About,			tr("About"),			true,	{}																																																				}
	  };

	// Enterprise lockdown: the Contact and Community entries are pure
	// outward-link surfaces, so when external links are disabled we drop the
	// rows entirely instead of greying them out. MainWindow::showContact()/
	// showCommunity() refuse to open the windows as well. In PRO builds the
	// Contact window targets the client's own JASP Services tracker (URLs
	// from forced.json) so it only goes when none of those URLs is set;
	// Community is not compiled into PRO at all.
	const bool contactChannelsEmpty =	Settings::value(Settings::CONTACT_URL_FEATURES).toString().isEmpty()
										&&	Settings::value(Settings::CONTACT_URL_BUGS).toString().isEmpty()
										&&	Settings::value(Settings::CONTACT_URL_CRASH_REPORT).toString().isEmpty();
	if (!Settings::value(Settings::EXTERNAL_LINKS_ENABLED).toBool() || contactChannelsEmpty)
		_data.erase(std::remove_if(_data.begin(), _data.end(), [contactChannelsEmpty](const DataRow& row)
		{
#ifdef PRO
			return row.operation == FileOperation::Community
				|| (contactChannelsEmpty && row.operation == FileOperation::Contact);
#else
			return row.operation == FileOperation::Contact || row.operation == FileOperation::Community;
#endif
		}), _data.end());
	
	// Enterprise lockdown: with the database or OSF settings off we drop
	// those panes from every file operation (Open, Save As, Export, Sync
	// Data, ...) so the sections never show in the file menu — the resource
	// buttons are the only way in. PRO builds compile the OSF pane out
	// entirely (#ifndef PRO in ResourceButtons), making the OSF setting a
	// no-op there.
	const bool databaseEnabled =	Settings::value(Settings::DATABASE_ENABLED).toBool();
	const bool osfEnabled =		Settings::value(Settings::OSF_ENABLED).toBool();
	if (!databaseEnabled || !osfEnabled)
		for (DataRow & row : _data)
		{
			if (!databaseEnabled)	row.resourceButtons.erase(ResourceButtons::Database);
			if (!osfEnabled)		row.resourceButtons.erase(ResourceButtons::OSF);
		}
	
	
	if(JaspTheme::currentTheme())
	{
		
		QFontMetricsF ribbonMetrics(JaspTheme::currentTheme()->fontRibbon());
		
		for(const auto & action : _data)
			_width = std::max(_width, int(ribbonMetrics.boundingRect(action.name).width()));
		
		emit widthChanged();
	}
}

QVariant ActionButtons::data(const QModelIndex &index, int role)	const
{
	if(index.row() < 0 || index.row() >= rowCount())
		return QVariant();

	size_t rij = size_t(index.row());

	switch(role)
	{
	case Qt::DisplayRole:
	case NameRole:				return _data[rij].name;
	case TypeRole:				return _data[rij].operation;
	case EnabledRole:			return _data[rij].enabled;
	case SelectedRole:			return _data[rij].operation == _selected;
	case ResourceButtonsRole:	return _data[rij].resourceButtons.size() > 0;
	default:					throw std::runtime_error("Unknown role for actionButtons!");
	}
}


bool ActionButtons::setData(const QModelIndex &index, const QVariant &value, int role)
{
	if(index.row() < 0 || index.row() >= rowCount() || role != EnabledRole)
		return false;

	bool & ref = _data[size_t(index.row())].enabled;

	if(ref != value.toBool())
	{
		ref = value.toBool();
		emit dataChanged(index, index, {EnabledRole});
	}

	return true;
}

QHash<int, QByteArray>	ActionButtons::roleNames() const
{
	static const QHash<int, QByteArray> roles = {
		{ NameRole,				"nameRole"			},
		{ TypeRole,				"typeRole"			},
		{ EnabledRole,			"enabledRole"		},
		{ SelectedRole,			"selectedRole"		},
		{ ResourceButtonsRole,	"hasSubMenuRole"	}};

	return roles;
}

void ActionButtons::setEnabled(FileOperation operation, bool enabledState)
{
	auto it = _opToIndex.find(operation);
	if(it == _opToIndex.end()) //unknown operation: do not insert a default index
		return;

	setData(index(int(it->second), 0), enabledState, EnabledRole);
}

void ActionButtons::setSelectedAction(FileOperation selectedAction)
{
	if (_selected == selectedAction)
		return;

	bool		oldIsNone = _selected		== FileOperation::None,
				newIsNone = selectedAction	== FileOperation::None;

	//find() instead of operator[]: a lookup must not insert a default index
	auto oldIt = _opToIndex.find(_selected),
		 newIt = _opToIndex.find(selectedAction);

	QModelIndex	oldIndex = index(oldIsNone || oldIt == _opToIndex.end() ? 0 : int(oldIt->second)),
				newIndex = index(newIsNone || newIt == _opToIndex.end() ? 0 : int(newIt->second));

	_selected = selectedAction;

	if(!oldIsNone)	emit dataChanged(oldIndex, oldIndex);
	if(!newIsNone)	emit dataChanged(newIndex, newIndex);

	emit selectedActionChanged(_selected);
}

void ActionButtons::refresh()
{
	beginResetModel();

	std::vector<DataRow> savedata = _data;

	loadButtonData();

	//loadButtonData can drop rows (enterprise lockdown), so rebuild the lookup with it
	_opToIndex.clear();
	for(size_t i=0; i<_data.size(); i++)
		_opToIndex[_data[i].operation] = i;

	for(int i=0 ; i < savedata.size() ; i++)
		_data[i].enabled = savedata[i].enabled;

	endResetModel();
}

std::set<ResourceButtons::ButtonType> ActionButtons::resourceButtonsForButton(FileOperation button)
{
	if(button == None) return {};

	auto it = _opToIndex.find(button);
	if(it == _opToIndex.end() || it->second >= _data.size()) //unknown operation: do not insert a default index
		return {};

	return _data[it->second].resourceButtons;
}

void ActionButtons::selectButtonUp()
{
	auto selIt = _opToIndex.find(_selected);
	int idx = _selected == None ? 1 : (selIt == _opToIndex.end() ? 0 : int(selIt->second));

	for(int move = 1; move < _data.size(); move++)
	{
		size_t idxUp = ((_data.size() + idx) - move) % _data.size();

		if(_data[idxUp].enabled)
		{
			setSelectedAction(_data[idxUp].operation);
			return;
		}
	}
}

void ActionButtons::selectButtonDown()
{
	auto selIt = _opToIndex.find(_selected);
	int idx = _selected == None ? int(_data.size()) - 1 : (selIt == _opToIndex.end() ? 0 : int(selIt->second));

	for(int move = 1; move < _data.size(); move++)
	{
		size_t idxDown = (idx + move) % _data.size();

		if(_data[idxDown].enabled)
		{
			setSelectedAction(_data[idxDown].operation);
			return;
		}
	}
}

void ActionButtons::selectFirstButtonIfNoneSelected()
{
	if(_selected == None)
		for(const DataRow & row : _data)
			if(row.enabled)
			{
				setSelectedAction(row.operation);
				return;
			}
}

int ActionButtons::width() const
{
	return _width;
}

void ActionButtons::setWidth(int newWidth)
{
	if (_width == newWidth)
		return;
	_width = newWidth;
	emit widthChanged();
}
