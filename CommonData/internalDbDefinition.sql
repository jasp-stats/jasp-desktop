-- This file is automatically converted to an includable string at internalDbDefintion.h for inclusion

CREATE TABLE Workspace ( 
	id					INTEGER PRIMARY KEY,
	showRSyntax			INT DEFAULT 0	
);

CREATE TABLE DataSets (
	id					INTEGER PRIMARY KEY,
	dataFilePath		TEXT,
	dataFileTimestamp	INT DEFAULT 0,
	description			TEXT,
	title				TEXT DEFAULT '',
	databaseJson		TEXT, 
	emptyValuesJson		TEXT, 
	revision			INT DEFAULT 0, 
	dataFileSynch		INT,
	csvDelimiter		INT DEFAULT 0,
	importLocale		TEXT DEFAULT "",
	codeType			TEXT NULL, 
	rCode				TEXT NULL, 
	invalidated			INT NULL,
	error				TEXT NULL, 
	defaultInputFilter	INT NULL,
	constructorJson		TEXT NULL,
	rowCount		INT DEFAULT 0
);

CREATE TABLE Filters ( 
	id				INTEGER PRIMARY KEY, 
	dataSet			INT, 
	rFilter			TEXT,
	name			TEXT, 
	generatedFilter TEXT, 
	constructorJson TEXT, 
	constructorR	TEXT, 
	errorMsg		TEXT,
	invalidated		INT DEFAULT 1,
	revision		INT DEFAULT 0, 
	sortColumn		TEXT	NULL,
	sortDescending	INT		NULL,
	
	FOREIGN KEY(dataSet) REFERENCES DataSets(id)
);

CREATE TABLE Columns
( 
	id					INTEGER PRIMARY KEY, 
	dataSet				INT, 
	name				TEXT, 
	title				TEXT, 
	description			TEXT, 
	columnType			TEXT,
	computeFilter		TEXT DEFAULT "",
	colIdx				INT, 
	autoSortByValue		INT,
	dropLevels			INT,
	invalidated			INT		NULL,
	hasLabels			INT		DEFAULT 0,
	codeType			TEXT	NULL, 
	rCode				TEXT	NULL, 
	error				TEXT	NULL, 
	constructorJson		TEXT	NULL, 
	analysisID			INT		NULL, 
	emptyValuesJson		TEXT	NULL,
	displayWidth		INT		NULL,
	currencyCode		TEXT	NULL,
	timezone			TEXT	NULL,
	revision			INT		DEFAULT 0, 
	
	FOREIGN KEY(dataSet) REFERENCES DataSets(id)
);

CREATE TABLE Labels
(
	id					INTEGER PRIMARY KEY,
	columnId			INT,
	value				INT,
	ordering			INT,
	filterAllows		INT,
	userAdded			INT DEFAULT 0,
	label				TEXT,
	originalValueJson	TEXT,
	description			TEXT,
	marker				INT DEFAULT 0,

	FOREIGN KEY(columnId) REFERENCES Columns(id)
);


