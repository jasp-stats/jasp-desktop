#ifndef UTILENUMS_H
#define UTILENUMS_H
#include "enumutilities.h"

DECLARE_ENUM(FileTypeBase,	jasp = 0, html, csv, txt, tsv, sav, zsav, ods, xls, xlsx, pdf, sas7bdat, sas7bcat, por, xpt, dta, database, rdata, rds, mwx, mpx, mtw, mpj, mtp, empty, unknown );

//const QStringList Database::dbTypes() const should be updated if DbType is changed.
//New types go at the end: the index is stored in the settings. QCLICKHOUSE is JASP's own driver (see ClickHouseSqlDriver).
DECLARE_ENUM(DbType,		NOTCHOSEN, QDB2, /*QIBASE,*/ QMYSQL, QOCI, QODBC, QPSQL, QSQLITE, /* QSQLITE2, QTDS,*/ QCLICKHOUSE );

#endif // UTILENUMS_H
