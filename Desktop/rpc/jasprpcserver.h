//
// JaspRpcServer - HTTP transport for JASP-RPC using QtHttpServer.
//
// Binds a QHttpServer to a QTcpServer, exposes a single POST /rpc endpoint.
// Incoming JSON-RPC bodies are forwarded to JaspRpcDispatcher and the result
// is sent back as HTTP 200 with Content-Type: application/json.
//

#ifndef JASPRPCSERVER_H
#define JASPRPCSERVER_H

#include <QObject>
#include <QHostAddress>
#include <QHttpServer>
#include <QTcpServer>
#include <memory>
#include <string>

class JaspRpcDispatcher;

class JaspRpcServer : public QObject
{
	Q_OBJECT

public:
	/// Construct a server.
	/// The dispatcher must outlive the server.
	explicit JaspRpcServer(JaspRpcDispatcher& dispatcher,
                           QObject* parent = nullptr,
	                       const QString& host = "127.0.0.1",
                           quint16 port = 48164,
                           const QString& endpointPath = "/rpc");

	~JaspRpcServer() override;

	/// Start listening on the configured host and port. Returns true on success.
	bool start();

	/// Start listening on loopback (127.0.0.1) with an OS-assigned ephemeral port,
	/// ignoring the configured host/port. Used for short-lived internal callers
	/// (e.g. Autostat Report) when the user has the RPC server disabled.
	bool startLocalOnly();

	/// Stop listening.
	void stop();

	/// Whether the listener is currently accepting connections.
	bool isListening() const { return _tcpServer && _tcpServer->isListening(); }

	/// Return the actual port (useful when port=0 was passed).
	quint16 serverPort() const;

	/// Return the configured listen host (e.g. "127.0.0.1").
	const QString& host() const { return _host; }

	/// Return the actual bound host when listening (e.g. "127.0.0.1" after startLocalOnly()),
	/// falling back to the configured host if not listening.
	QString activeHost() const;

	/// Also serve web pages (requests with an Origin header, CORS pre-flight). Off by default: any page open in
	/// the user's browser could then drive JASP, and so run R code.
	void setAllowBrowsers(bool allow);

private:
	/// Shared listener setup for start() and startLocalOnly().
	bool startListening(const QHostAddress& address, quint16 port);

	/// Why a request must be refused, empty when it may be dispatched. Unless browsers are allowed, only local
	/// non-browser clients (e.g. jasp-mcp) are served.
	QString rejectionReason(const QHttpServerRequest& request) const;

	JaspRpcDispatcher& _dispatcher;
	QString             _host;
	quint16             _port;
	QString             _endpointPath;
	QHttpServer         _httpServer;
	QTcpServer*         _tcpServer = nullptr;
	bool                _routesRegistered = false;
	bool                _bound = false;
	bool                _allowBrowsers = false;
};

#endif // JASPRPCSERVER_H
