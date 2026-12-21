#include "plotschemehandler.h"
#include "tempfiles.h"
#include "schemehandlerutils.h"

PlotSchemeHandler::PlotSchemeHandler(QObject *parent) : QWebEngineUrlSchemeHandler(parent)
{
	QQuickWebEngineProfile::defaultProfile()->installUrlSchemeHandler("plot", this);
}

void PlotSchemeHandler::createUrlScheme()
{
	QWebEngineUrlScheme plotScheme = QWebEngineUrlScheme("plot");
	plotScheme.setFlags(QWebEngineUrlScheme::ContentSecurityPolicyIgnored);
	plotScheme.setSyntax(QWebEngineUrlScheme::Syntax::Path);
	QWebEngineUrlScheme::registerScheme(plotScheme);
}

void PlotSchemeHandler::requestStarted(QWebEngineUrlRequestJob *request)
{
	QUrl	fileUrl		= request->requestUrl();
	//Maybe we could remove the whole ?rev=number thing because we are not caching anything here. But maybe webengine does, Im leaving it for now to avoid too many changes.

	//The URL path is untrusted: it must resolve inside the session directory, and the
	//resolved path must really end in .png (the old substring check accepted
	//"x.png/../../etc/passwd" and any path merely containing ".png").
	const QString resolved = SchemeHandlerUtils::containedPathUnderRoot(
		QString::fromStdString(TempFiles::sessionDirName()),
		fileUrl.toString(QUrl::RemoveScheme | QUrl::RemoveQuery));

	if(resolved.isEmpty())
	{
		request->fail(QWebEngineUrlRequestJob::Error::UrlInvalid);
		return;
	}

	if(!QFile::exists(resolved))
	{
		request->fail(QWebEngineUrlRequestJob::Error::UrlNotFound);
		return;
	}

	if(!resolved.endsWith(".png", Qt::CaseInsensitive))
	{
		request->fail(QWebEngineUrlRequestJob::Error::UrlInvalid);
		return;
	}

	QFile * png = new QFile(resolved, request);
	png->open(QIODevice::ReadOnly);

	request->reply("image/png", png);
}
