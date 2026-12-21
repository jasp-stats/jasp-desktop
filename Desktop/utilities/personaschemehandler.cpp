//
// PersonaSchemeHandler - serves persona image files via jaspPersona:// scheme.
//

#include "personaschemehandler.h"
#include <QWebEngineUrlScheme>
#include <QQuickWebEngineProfile>
#include <QWebEngineUrlRequestJob>
#include <QFile>
#include <QDir>
#include "log.h"
#include "schemehandlerutils.h"

PersonaSchemeHandler::PersonaSchemeHandler(QObject *parent)
	: QWebEngineUrlSchemeHandler{parent}
{
	QQuickWebEngineProfile::defaultProfile()->installUrlSchemeHandler("jaspPersona", this);
}

void PersonaSchemeHandler::createUrlScheme()
{
	QWebEngineUrlScheme scheme("jaspPersona");
	scheme.setFlags(QWebEngineUrlScheme::ContentSecurityPolicyIgnored);
	scheme.setSyntax(QWebEngineUrlScheme::Syntax::Path);
	QWebEngineUrlScheme::registerScheme(scheme);
}

void PersonaSchemeHandler::requestStarted(QWebEngineUrlRequestJob *request)
{
	QString fileName = request->requestUrl().toString(QUrl::RemoveScheme | QUrl::RemoveQuery);

	// Strip leading slashes
	while (fileName.startsWith('/'))
		fileName = fileName.mid(1);

	//The URL path is untrusted input (the chat page renders AI output, and its system
	//prompt explicitly treats data contents as untrusted - prompt injection can reference
	//exactly these URLs). Only existing image files resolved inside the persona roots are
	//served: traversal ("../../") and symlink escapes are refused, and so is anything
	//that is not an image extension (the handler used to serve *any* file as image/png).
	QString fullPath = SchemeHandlerUtils::containedPathUnderRoot(m_personasDir, fileName);

	if (fullPath.isEmpty() && !m_resourcesPersonasDir.isEmpty())
		fullPath = SchemeHandlerUtils::containedPathUnderRoot(m_resourcesPersonasDir, fileName);

	if (fullPath.isEmpty()
	 || !QFile::exists(fullPath)
	 || !SchemeHandlerUtils::endsWithAny(fullPath, {".png", ".jpg", ".jpeg", ".gif", ".svg"}))
	{
		Log::log() << "PersonaSchemeHandler: refusing request for: " << fileName.toStdString() << std::endl;
		request->fail(QWebEngineUrlRequestJob::Error::UrlNotFound);
		return;
	}

	Log::log() << "PersonaSchemeHandler serving: " << fullPath.toStdString() << std::endl;

	QFile *file = new QFile(fullPath, request);
	file->open(QIODevice::ReadOnly);

	// Determine MIME type from extension
	QString mime = "image/png";
	if (fullPath.endsWith(".jpg") || fullPath.endsWith(".jpeg"))
		mime = "image/jpeg";
	else if (fullPath.endsWith(".gif"))
		mime = "image/gif";
	else if (fullPath.endsWith(".svg"))
		mime = "image/svg+xml";

	request->reply(mime.toUtf8(), file);
}
