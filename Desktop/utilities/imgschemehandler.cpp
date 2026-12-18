#include "imgschemehandler.h"
#include <QWebEngineUrlScheme>
#include <QQuickWebEngineProfile>
#include <QWebEngineUrlRequestJob>
#include <QFile>
#include <QIODevice>
#include "modules/dynamicmodules.h"
#include "log.h"
#include "schemehandlerutils.h"

using namespace Modules;

ImgSchemeHandler::ImgSchemeHandler(QObject *parent)
	: QWebEngineUrlSchemeHandler{parent}
{
	QQuickWebEngineProfile::defaultProfile()->installUrlSchemeHandler("img", this);
}

void ImgSchemeHandler::createUrlScheme()
{
	QWebEngineUrlScheme imgScheme = QWebEngineUrlScheme("img");
	imgScheme.setFlags(QWebEngineUrlScheme::ContentSecurityPolicyIgnored);
	imgScheme.setSyntax(QWebEngineUrlScheme::Syntax::Path);
	QWebEngineUrlScheme::registerScheme(imgScheme);
}

void ImgSchemeHandler::requestStarted(QWebEngineUrlRequestJob *request)
{
	QString filePath	= request->requestUrl().toString(QUrl::RemoveScheme | QUrl::RemoveQuery);

	Log::log() << "ImgSchemeHandler got file: " << filePath << std::endl;

	QStringList filePathElements = filePath.split("/");

	DynamicModule * mod = filePathElements.size() > 0 ? DynamicModules::dynMods()->dynamicModuleLowerCased(filePathElements[0])  : nullptr;

	if(!mod)
	{
		Log::log() <<  "Url is invalid, #" << filePathElements.size() << " elements, and first is: " << (filePathElements.size() > 0 ? filePathElements[0] : "...") << std::endl;
		request->fail(QWebEngineUrlRequestJob::Error::UrlInvalid);
		return;
	}

	//So its both correctly identifying a module and refers to an image. Now to load it,
	//but only if the requested relative path stays inside the module's install folder:
	//the URL is untrusted input (the results page renders AI output too), and the old
	//reconstruction neither filtered ".." nor resolved symlinks. NB: there is deliberately
	//no substring check on the raw URL here (the old `indexOf(".png")` gate) - it rejected
	//every non-png/svg image before the real whitelist below could even run, and substring
	//matching is not path validation.
	const QString moduleName = filePathElements[0];
	filePathElements.remove(0);
	const QString moduleRoot	= tq(DynamicModules::dynMods()->dynamicModuleLowerCased(moduleName)->moduleInstFolder());
	const QString resolved		= SchemeHandlerUtils::containedPathUnderRoot(moduleRoot, filePathElements.join('/'));

	if(resolved.isEmpty())
	{
		Log::log() << "Url is invalid because it escapes the module folder" << std::endl;
		request->fail(QWebEngineUrlRequestJob::Error::UrlInvalid);
		return;
	}

	if(!QFile::exists(resolved))
	{
		request->fail(QWebEngineUrlRequestJob::Error::UrlNotFound);
		return;
	}

	if(!SchemeHandlerUtils::endsWithAny(resolved, {".png", ".jpg", ".jpeg", ".gif", ".svg"}))
	{
		Log::log() << "Url is invalid because it doesnt end in .svg, .png, .jpg or .gif" << std::endl;
		request->fail(QWebEngineUrlRequestJob::Error::UrlInvalid);
		return;
	}

	Log::log() << "Is img from module " << moduleName << " and resolved imgpath is: " << resolved << std::endl;

	QFile * img = new QFile(resolved, request);
	img->open(QIODevice::ReadOnly);

	QString mime = "image/png";
	if(resolved.endsWith(".svg", Qt::CaseInsensitive))
		mime = "image/svg+xml";
	else if(resolved.endsWith(".jpg", Qt::CaseInsensitive) || resolved.endsWith(".jpeg", Qt::CaseInsensitive))
		mime = "image/jpeg";
	else if(resolved.endsWith(".gif", Qt::CaseInsensitive))
		mime = "image/gif";

	request->reply(mime.toUtf8(), img);
}
