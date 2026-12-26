// Remove block
fact { all self_ : TLSFeatures | always (self_ in alive_TLSFeatures implies (all  TLSFeatures_1 : (self_ & alive_TLSFeatures) | after (TLSFeatures_1 in (alive_TLSFeatures)))) }
fact { all self_ : TLSFeatures | always (self_ in alive_TLSFeatures implies (all  TLSFeatures_1 : (self_ & alive_TLSFeatures) | (not before not (!(some root))) || (before (TLSFeatures_1 in (alive_TLSFeatures))))) }
// Remove block
fact { all self_ : annonymousMode | always (self_ in alive_annonymousMode implies (all  annonymousMode_1 : (self_ & alive_annonymousMode) | after (not some self_.(@p_annonymousMode :> alive_TLSFeatures) or (annonymousMode_1 in ((self_.(@p_annonymousMode :> alive_TLSFeatures)).@r_annonymousMode))))) }
fact { all self_ : annonymousMode | always (self_ in alive_annonymousMode implies (all  annonymousMode_1 : (self_ & alive_annonymousMode) | (not before (some self_.(@p_annonymousMode :> alive_TLSFeatures) and not (!(some self_.(@p_annonymousMode :> alive_TLSFeatures))))) || (before (some self_.(@p_annonymousMode :> alive_TLSFeatures) and (annonymousMode_1 in ((self_.(@p_annonymousMode :> alive_TLSFeatures)).@r_annonymousMode)))))) }

// Remove block

fact { all self_ : clientAuthentication | always (self_ in alive_clientAuthentication implies (all  clientAuthentication_1 : (self_ & alive_clientAuthentication) | after (not some self_.(@p_clientAuthentication :> alive_TLSFeatures) or (clientAuthentication_1 in ((self_.(@p_clientAuthentication :> alive_TLSFeatures)).@r_clientAuthentication))))) }
fact { all self_ : clientAuthentication | always (self_ in alive_clientAuthentication implies (all  clientAuthentication_1 : (self_ & alive_clientAuthentication) | (not before (some self_.(@p_clientAuthentication :> alive_TLSFeatures) and not (!(some self_.(@p_clientAuthentication :> alive_TLSFeatures))))) || (before (some self_.(@p_clientAuthentication :> alive_TLSFeatures) and (clientAuthentication_1 in ((self_.(@p_clientAuthentication :> alive_TLSFeatures)).@r_clientAuthentication)))))) }
// Remove block
fact { all self_ : serverHelloRequestMessage | always (self_ in alive_serverHelloRequestMessage implies (all  serverHelloRequestMessage_1 : (self_ & alive_serverHelloRequestMessage) | after (serverHelloRequestMessage_1 in (alive_serverHelloRequestMessage)))) }
fact { all self_ : serverHelloRequestMessage | always (self_ in alive_serverHelloRequestMessage implies (all  serverHelloRequestMessage_1 : (self_ & alive_serverHelloRequestMessage) | (not before not (!(some root))) || (before (serverHelloRequestMessage_1 in (alive_serverHelloRequestMessage))))) }

// Remove block

fact { all self_ : serverHelloMessage | always (self_ in alive_serverHelloMessage implies (all  serverHelloMessage_1 : (self_ & alive_serverHelloMessage) | after (serverHelloMessage_1 in (alive_serverHelloMessage)))) }
fact { all self_ : serverHelloMessage | always (self_ in alive_serverHelloMessage implies (all  serverHelloMessage_1 : (self_ & alive_serverHelloMessage) | (not before not (!(some root))) || (before (serverHelloMessage_1 in (alive_serverHelloMessage))))) }
// Remove block
fact { all self_ : serverCertificateMessage | always (self_ in alive_serverCertificateMessage implies (all  serverCertificateMessage_1 : (self_ & alive_serverCertificateMessage) | after (serverCertificateMessage_1 in (alive_serverCertificateMessage)))) }
fact { all self_ : serverCertificateMessage | always (self_ in alive_serverCertificateMessage implies (all  serverCertificateMessage_1 : (self_ & alive_serverCertificateMessage) | (not before not (!(some root))) || (before (serverCertificateMessage_1 in (alive_serverCertificateMessage))))) }

// Remove block

fact { all self_ : serverKeyExchangeMessage | always (self_ in alive_serverKeyExchangeMessage implies (all  serverKeyExchangeMessage_1 : (self_ & alive_serverKeyExchangeMessage) | after (serverKeyExchangeMessage_1 in (alive_serverKeyExchangeMessage)))) }
fact { all self_ : serverKeyExchangeMessage | always (self_ in alive_serverKeyExchangeMessage implies (all  serverKeyExchangeMessage_1 : (self_ & alive_serverKeyExchangeMessage) | (not before not (!(some root))) || (before (serverKeyExchangeMessage_1 in (alive_serverKeyExchangeMessage))))) }
// Remove block
fact { all self_ : serverCertificateRequestMessage | always (self_ in alive_serverCertificateRequestMessage implies (all  serverCertificateRequestMessage_1 : (self_ & alive_serverCertificateRequestMessage) | after (serverCertificateRequestMessage_1 in (alive_serverCertificateRequestMessage)))) }
fact { all self_ : serverCertificateRequestMessage | always (self_ in alive_serverCertificateRequestMessage implies (all  serverCertificateRequestMessage_1 : (self_ & alive_serverCertificateRequestMessage) | (not before not (!(some root))) || (before (serverCertificateRequestMessage_1 in (alive_serverCertificateRequestMessage))))) }

// Remove block

fact { all self_ : serverHelloDoneMessage | always (self_ in alive_serverHelloDoneMessage implies (all  serverHelloDoneMessage_1 : (self_ & alive_serverHelloDoneMessage) | after (serverHelloDoneMessage_1 in (alive_serverHelloDoneMessage)))) }
fact { all self_ : serverHelloDoneMessage | always (self_ in alive_serverHelloDoneMessage implies (all  serverHelloDoneMessage_1 : (self_ & alive_serverHelloDoneMessage) | (not before not (!(some root))) || (before (serverHelloDoneMessage_1 in (alive_serverHelloDoneMessage))))) }
// Remove block
fact { all self_ : serverChangeCipherSpecMessage | always (self_ in alive_serverChangeCipherSpecMessage implies (all  serverChangeCipherSpecMessage_1 : (self_ & alive_serverChangeCipherSpecMessage) | after (serverChangeCipherSpecMessage_1 in (alive_serverChangeCipherSpecMessage)))) }
fact { all self_ : serverChangeCipherSpecMessage | always (self_ in alive_serverChangeCipherSpecMessage implies (all  serverChangeCipherSpecMessage_1 : (self_ & alive_serverChangeCipherSpecMessage) | (not before not (!(some root))) || (before (serverChangeCipherSpecMessage_1 in (alive_serverChangeCipherSpecMessage))))) }

// Remove block

fact { all self_ : serverFinishedMessage | always (self_ in alive_serverFinishedMessage implies (all  serverFinishedMessage_1 : (self_ & alive_serverFinishedMessage) | after (serverFinishedMessage_1 in (alive_serverFinishedMessage)))) }
fact { all self_ : serverFinishedMessage | always (self_ in alive_serverFinishedMessage implies (all  serverFinishedMessage_1 : (self_ & alive_serverFinishedMessage) | (not before not (!(some root))) || (before (serverFinishedMessage_1 in (alive_serverFinishedMessage))))) }
// Remove block
fact { all self_ : protocolMismatch | always (self_ in alive_protocolMismatch implies (all  protocolMismatch_1 : (self_ & alive_protocolMismatch) | after (protocolMismatch_1 in (alive_protocolMismatch)))) }
fact { all self_ : protocolMismatch | always (self_ in alive_protocolMismatch implies (all  protocolMismatch_1 : (self_ & alive_protocolMismatch) | (not before not (!(some root))) || (before (protocolMismatch_1 in (alive_protocolMismatch))))) }

// Remove block

fact { all self_ : clientHelloMessage | always (self_ in alive_clientHelloMessage implies (all  clientHelloMessage_1 : (self_ & alive_clientHelloMessage) | after (clientHelloMessage_1 in (alive_clientHelloMessage)))) }
fact { all self_ : clientHelloMessage | always (self_ in alive_clientHelloMessage implies (all  clientHelloMessage_1 : (self_ & alive_clientHelloMessage) | (not before not (!(some root))) || (before (clientHelloMessage_1 in (alive_clientHelloMessage))))) }
// Remove block
fact { all self_ : clientCertificateMessage | always (self_ in alive_clientCertificateMessage implies (all  clientCertificateMessage_1 : (self_ & alive_clientCertificateMessage) | after (clientCertificateMessage_1 in (alive_clientCertificateMessage)))) }
fact { all self_ : clientCertificateMessage | always (self_ in alive_clientCertificateMessage implies (all  clientCertificateMessage_1 : (self_ & alive_clientCertificateMessage) | (not before not (!(some root))) || (before (clientCertificateMessage_1 in (alive_clientCertificateMessage))))) }

// Remove block

fact { all self_ : clientKeyExchangeMessage | always (self_ in alive_clientKeyExchangeMessage implies (all  clientKeyExchangeMessage_1 : (self_ & alive_clientKeyExchangeMessage) | after (clientKeyExchangeMessage_1 in (alive_clientKeyExchangeMessage)))) }
fact { all self_ : clientKeyExchangeMessage | always (self_ in alive_clientKeyExchangeMessage implies (all  clientKeyExchangeMessage_1 : (self_ & alive_clientKeyExchangeMessage) | (not before not (!(some root))) || (before (clientKeyExchangeMessage_1 in (alive_clientKeyExchangeMessage))))) }
// Remove block
fact { all self_ : certificateVerifyMessage | always (self_ in alive_certificateVerifyMessage implies (all  certificateVerifyMessage_1 : (self_ & alive_certificateVerifyMessage) | after (certificateVerifyMessage_1 in (alive_certificateVerifyMessage)))) }
fact { all self_ : certificateVerifyMessage | always (self_ in alive_certificateVerifyMessage implies (all  certificateVerifyMessage_1 : (self_ & alive_certificateVerifyMessage) | (not before not (!(some root))) || (before (certificateVerifyMessage_1 in (alive_certificateVerifyMessage))))) }

// Remove block

fact { all self_ : clientChangeCipherSpecMessage | always (self_ in alive_clientChangeCipherSpecMessage implies (all  clientChangeCipherSpecMessage_1 : (self_ & alive_clientChangeCipherSpecMessage) | after (clientChangeCipherSpecMessage_1 in (alive_clientChangeCipherSpecMessage)))) }
fact { all self_ : clientChangeCipherSpecMessage | always (self_ in alive_clientChangeCipherSpecMessage implies (all  clientChangeCipherSpecMessage_1 : (self_ & alive_clientChangeCipherSpecMessage) | (not before not (!(some root))) || (before (clientChangeCipherSpecMessage_1 in (alive_clientChangeCipherSpecMessage))))) }
// Remove block
fact { all self_ : clientFinishedMessage | always (self_ in alive_clientFinishedMessage implies (all  clientFinishedMessage_1 : (self_ & alive_clientFinishedMessage) | after (clientFinishedMessage_1 in (alive_clientFinishedMessage)))) }
fact { all self_ : clientFinishedMessage | always (self_ in alive_clientFinishedMessage implies (all  clientFinishedMessage_1 : (self_ & alive_clientFinishedMessage) | (not before not (!(some root))) || (before (clientFinishedMessage_1 in (alive_clientFinishedMessage))))) }

// Remove block

fact { all self_ : applicationDataMessage | always (self_ in alive_applicationDataMessage implies (all  applicationDataMessage_1 : (self_ & alive_applicationDataMessage) | after (applicationDataMessage_1 in (alive_applicationDataMessage)))) }
fact { all self_ : applicationDataMessage | always (self_ in alive_applicationDataMessage implies (all  applicationDataMessage_1 : (self_ & alive_applicationDataMessage) | (not before not (!(some root))) || (before (applicationDataMessage_1 in (alive_applicationDataMessage))))) }
// Remove block
fact { all self_ : OurServer | always (self_ in alive_OurServer implies (all  OurServer_1 : (self_ & alive_OurServer) | after (OurServer_1 in (alive_OurServer)))) }
fact { all self_ : OurServer | always (self_ in alive_OurServer implies (all  OurServer_1 : (self_ & alive_OurServer) | (not before not (!(some root))) || (before (OurServer_1 in (alive_OurServer))))) }
// Remove block
fact { all self_ : aClient | always (self_ in alive_aClient implies (all  aClient_1 : (self_ & alive_aClient) | after (aClient_1 in (alive_aClient)))) }
fact { all self_ : aClient | always (self_ in alive_aClient implies (all  aClient_1 : (self_ & alive_aClient) | (not before not (!(some root))) || (before (aClient_1 in (alive_aClient))))) }
// Remove block
fact { all self_ : Protocol | always (self_ in alive_Protocol implies (all  Protocol_1 : (self_ & alive_Protocol) | after (Protocol_1 in (alive_Protocol)))) }
fact { all self_ : Protocol | always (self_ in alive_Protocol implies (all  Protocol_1 : (self_ & alive_Protocol) | (not before not (!(some root))) || (before (Protocol_1 in (alive_Protocol))))) }
// Remove block
fact { all self_ : client | always (self_ in alive_client implies (all  client_1 : (self_ & alive_client) | after (not some self_.(@p_client :> alive_Protocol) or (client_1 in ((self_.(@p_client :> alive_Protocol)).@r_client))))) }
fact { all self_ : client | always (self_ in alive_client implies (all  client_1 : (self_ & alive_client) | (not before (some self_.(@p_client :> alive_Protocol) and not (!(some self_.(@p_client :> alive_Protocol))))) || (before (some self_.(@p_client :> alive_Protocol) and (client_1 in ((self_.(@p_client :> alive_Protocol)).@r_client)))))) }
fact { all self_ : client | always (self_ in alive_client implies (all  client_1 : (self_ & alive_client) | all  client_2 : client_1.@client_ref | after (not some self_.(@p_client :> alive_Protocol) or ((some client_1.@client_ref) => (client_2 in (client_1.@client_ref)))))) }

// Remove block

fact { all self_ : server | always (self_ in alive_server implies (all  server_1 : (self_ & alive_server) | after (not some self_.(@p_server :> alive_Protocol) or (server_1 in ((self_.(@p_server :> alive_Protocol)).@r_server))))) }
fact { all self_ : server | always (self_ in alive_server implies (all  server_1 : (self_ & alive_server) | (not before (some self_.(@p_server :> alive_Protocol) and not (!(some self_.(@p_server :> alive_Protocol))))) || (before (some self_.(@p_server :> alive_Protocol) and (server_1 in ((self_.(@p_server :> alive_Protocol)).@r_server)))))) }
fact { all self_ : server | always (self_ in alive_server implies (all  server_1 : (self_ & alive_server) | all  server_2 : server_1.@server_ref | after (not some self_.(@p_server :> alive_Protocol) or ((some server_1.@server_ref) => (server_2 in (server_1.@server_ref)))))) }
