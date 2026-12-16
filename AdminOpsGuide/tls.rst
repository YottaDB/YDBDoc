.. ###############################################################
.. #                                                             #
.. # Copyright (c) 2017-2026 YottaDB LLC and/or its subsidiaries.#
.. # All rights reserved.                                        #
.. #                                                             #
.. # Portions Copyright (c) Fidelity National                    #
.. # Information Services, Inc. and/or its subsidiaries.         #
.. #                                                             #
.. #     This document contains the intellectual property        #
.. #     of its copyright holder(s), and is made available       #
.. #     under a license.  If you do not know the terms of       #
.. #     the license, please stop and do not read further.       #
.. #                                                             #
.. ###############################################################

.. index::
   TLS Configuration File

==============================================
Appendix F : Creating a TLS Configuration File
==============================================

.. contents::
   :depth: 3

To use TLS with YottaDB sockets, see `TLS on YottaDB <../ProgrammersGuide/ioproc.html#tls-on-yottadb>`_ of the M Programming Guide.

------------------------------------
Creating a TLS Configuration File
------------------------------------

YottaDB ships with a reference implementation of the encryption plugin, which uses OpenSSL to perform various operations for TLS replication and/or TLS-enabled sockets.

OpenSSL options are controlled by a configuration file in libconfig format. This configuration file is pointed to by the ydb_crypt_config environment variable. The use of the ydb_crypt_config environment variable requires the libconfig library to be installed.

A configuration file is divided into two sections: a database encryption section and a TLS section. The database encryption section contains a list of database files and their corresponding key files. You do not need a database encryption section if you are not using an encrypted database, nor a TLS section if you are not using TLS for replication or sockets. The TLS section contains information needed for OpenSSL, such as the location of root certification authority certificates and leaf-level certificates with their corresponding private keys.

Here is a sample configuration file:

.. code-block:: none

   /* Database encryption section */
    database: {
        keys: (
              {
                 dat: "/tmp/yottadb.dat";  /* Encrypted database file. */
                 key: "/tmp/yottadb.key";  /* Encrypted symmetric key. */
              },
              {
                 dat: "/tmp/a.dat";
                 key: "/tmp/a.key";
              },
              ...
        );
    }

    /* TLS section */

    tls: {
           verify-depth: 7;
           CAfile: "/home/jdoe/current/tls/certs/CA/ydbCA.crt";
           CApath: "/home/jdoe/current/tls/certs/CA/";
           session-timeout: 600;

           /* List of certificate/key pairs specified by identifiers. */
           PRODUCTION: {
                         format: "PEM";
                         /* Path to the certificate. */
                         cert: "/home/jdoe/current/tls/certs/Malvern.crt";
                         key: "/home/jdoe/current/tls/certs/Malvern.key";
           };

           DEVELOPMENT: {
                          format: "PEM";
                          cert: "/home/jdoe/current/tls/certs/BrynMawr.crt";
                          key: "/home/jdoe/current/tls/certs/BrynMawr.key";
           };
     };


The environment variable ydb_tls_passwd_<tlsid> must specify an obfuscated version of the password for the client's private key. Use the maskpass utility provided with your YottaDB distribution to create an obfuscated password.

YottaDB does not require a password for the private key associated with TLS Server Certificates, for example, certificates from `ACME <https://en.wikipedia.org/wiki/Automatic_Certificate_Management_Environment>`_ protocol providers such as `Let's Encrypt <https://letsencrypt.org/>`_.

-------------------------
Supported OpenSSL options
-------------------------

The :ref:`ydb-crypt-config` configuration file has two scopes for the following OpenSSL options. At the root of the TLS configuration, is a global configuration scope that applies to all tlsids listed in the configuration. Each tlsid can override the global configuration by redefining the same parameters. Any overridden option apply only to the specific tlsid configuration that defines it. The supported OpenSSL options are as follows:

++++++
CAFile
++++++

When used on the tls level (or the tlsid level if not provided at the tls level), it points to a file in PEM format describing the trusted CAs. The file can contain several CA certificates identified by sequences of:

.. code-block:: none

   -----BEGIN CERTIFICATE-----
   ... (CA certificate in base64 encoding) ...
   -----END CERTIFICATE-----

When specified for a server connection either in a tlsid level configuration file section or with a WRITE/TLS command, allows the server to inform the client of acceptable certificate authorities via the OpenSSL function SSL_set_client_CA_list(). The determinant definition for the acceptable list of certificate authorities sent to the client comes in descending order of priority from the one specified by the WRITE /TLS("renegotiate",...) command, the one specified by the CAfile value in the tlsid section used to establish the TLS connection and finally, the one specified at the tls level.

++++++
CApath
++++++

Points to a directory containing CA certificates in PEM format. The files each contain one CA certificate. The files are looked up by the CA subject name hash value, which must hence be available. If more than one certificate with the same name hash value exists, the extension must be different (e.g. 9d66eef0.0, 9d66eef0.1, etc). The directory is typically created by the OpenSSL tool 'c_rehash'. CApath is an alternative to CAfile.

+++++++++++
cipher-list
+++++++++++

Specifies which cryptographic algorithms to use. The format of this option is described by the OpenSSL ciphers man page. An empty string uses a default value of "ALL:!ADH:!LOW:!EXP:!MD5:@STRENGTH" for replication connections and the OpenSSL default cipher list for socket connections.

+++
crl
+++

Points to a file containing a list of revoked certificates. This file is created by the openssl utility.

++++++
format
++++++

Format of the certificate and private key pair. Currently, the YottaDB TLS plug-in only supports PEM format.

++++
cert
++++

Path to the certificate.

+++
key
+++

Path to the private key. If the private key is protected by a passphrase, an obfuscated version of the password should be specified in the environment variable which takes the form ydb_tls_passwd_<identifier>. Currently, the YottaDB TLS plug-in only supports RSA private keys.

When placing the private key for a certificate at the beginning of the certificate file, you may omit the "key" item from the configuration file. The format of the combined file is:

.. code-block:: none

   -----BEGIN RSA PRIVATE KEY-----
    [encoded key]
   -----END RSA PRIVATE KEY-----
    [empty line]
   -----BEGIN CERTIFICATE-----
    [encoded certificate]
   -----END CERTIFICATE-----
    [empty line]

++++++++++++++++++
plaintext-fallback
++++++++++++++++++

Takes an integer value. A positive value permits a replication server to fall back to plaintext communication when it cannot use TLS for a connection, as if it had been started with `PLAINTEXTFALLBACK <./dbrepl.html#no-plaintextfallback>`_. Zero or a negative value does not. A plaintext-fallback specified at the tls level applies to all tlsids; one specified in a tlsid section overrides the tls level value for that tlsid, whether to enable or disable fallback.

The plaintext-fallback option sets a default, which applies only when the MUPIP command that starts the server omits the [NO]PLAINTEXTFALLBACK qualifier. The qualifier, whether PLAINTEXTFALLBACK or NOPLAINTEXTFALLBACK, overrides the configuration file. When fallback is permitted, the server continues without TLS, and issues as a warning `TLSHANDSHAKE <../MessageRecovery/errors.html#tlshandshake>`_ if the TLS handshake fails, `TLSCONVSOCK <../MessageRecovery/errors.html#tlsconvsock>`_ if it cannot create a TLS socket for the connection, `REPLNOTLS <../MessageRecovery/errors.html#replnotls>`_ if the other side of the connection does not request TLS, or `TLSIOERROR <../MessageRecovery/errors.html#tlsioerror>`_ if a TLS send or receive fails on an established connection.

Since the TLS plugin reads the configuration file, the plaintext-fallback option is not available to a server that fails to load the plugin (`TLSDLLNOOPEN <../MessageRecovery/errors.html#tlsdllnoopen>`_) or to initialize TLS (`TLSINIT <../MessageRecovery/errors.html#tlsinit>`_). Only PLAINTEXTFALLBACK permits fallback after those errors.

YottaDB applies plaintext-fallback only to replication servers, and ignores it for SOCKET devices, because the fallback is part of the replication protocol. An application using SOCKET devices can achieve a similar result by checking `$DEVICE <../ProgrammersGuide/isv.html#device>`_ for the reason a TLS connection failed and reacting appropriately. For more information, refer to WRITE /TLS in the `WRITE Command <../ProgrammersGuide/ioproc.html#write-command>`_ section of the M Programmer's Guide.

++++++++++++++++++++++++
post-handshake-fallback
++++++++++++++++++++++++

Takes an integer value. A positive value enables a Receiver Server whose verify-mode specifies SSL_VERIFY_POST_HANDSHAKE to temporarily drop SSL_VERIFY_POST_HANDSHAKE when a TLS handshake with the Source Server fails because the Source Server does not support post-handshake authentication, for example, because it is misconfigured or runs an earlier release. The Receiver Server issues `TLSHANDSHAKE <../MessageRecovery/errors.html#tlshandshake>`_ as a warning, closes the connection, and accepts the next connection without SSL_VERIFY_POST_HANDSHAKE. After the next successful connection, it restores SSL_VERIFY_POST_HANDSHAKE for subsequent connections. As a result, the Receiver Server periodically issues TLSHANDSHAKE warnings until the Source Server supports post-handshake authentication. Zero or a negative value disables post-handshake-fallback. A post-handshake-fallback specified at the tls level applies to all tlsids; one specified in a tlsid section overrides the tls level value for that tlsid, whether to enable or disable fallback.

YottaDB applies post-handshake-fallback only to Receiver Servers, and ignores it for Source Servers and SOCKET devices. An application using SOCKET devices can achieve a similar result by checking `$DEVICE <../ProgrammersGuide/isv.html#device>`_ for the reason a TLS connection failed and reacting appropriately.

++++++++++++++
session-id-hex
++++++++++++++

Takes a string value which is used to set the SSL session_id context for server sockets, which may be specified in the tlsid section of a config file or on WRITE/TLS("RENEGOTIATE",...). See the OpenSSL man page for SSL_set_session_id_context for usage details. The value should consist of hexadecimal digits representing the desired value. Application code can call the %UTF2HEX utility routine to translate a character string to the corresponding string of hexadecimal digits. If neither the command or the associated tlsid section in the configuration file specify a session-id-hex option when creating the socket, YottaDB uses the current tlsid, translated into hexadecimal digits.

+++++++++++++++
session-timeout
+++++++++++++++

Timeout (in seconds) for a given session. If a connection disconnects and resumes within this time interval, the session is reused to speed up the TLS handshake. A value of 0 forces sessions to not be reused. The default value is 1 hour.

+++++++++++
ssl-options
+++++++++++

The ssl_options, documented in the man page for SSL_set_options, modify the default behavior of OpenSSL. When specifying multiple options, separate them with a colon (:) delimiter. The ssl-options specified in a labeled section add to, or override, those specified at the "tls" level. An exclamation mark ("!") preceding an option in a labeled section disables any default for that option specified at the tls: level; for example:

.. code-block:: none

   tls: {
   ssl-options: "SSL_OP_CIPHER_SERVER_PREFERENCE";
   mylabel: {
   ssl-options: "!SSL_OP_CIPHER_SERVER_PREFERENCE";
   };
   }

The configuration file pointed to by :code:`$ydb_crypt_config($gtmcrypt_config)` or provided by the WRITE/TLS command recognizes SSL_OP_NO_TLSv1_3, in the **ssl-options** list.

++++++++++++
verify-depth
++++++++++++

Certificate Authority (CA) verify depth provides an upper limit on the number of CAs to look up for verifying a given certificate. The depth count is described as "level 0:peer certificate", "level 1: CA certificate", "level 2: higher level CA certificate", and so on. The default verification depth is 9.

A verify-depth option specified in a labeled section applies to connections associated with that section.

++++++++++++
verify-level
++++++++++++

The verify-level option takes a string value to specify any additional certificate verification in addition to the basic OpenSSL verification. The only value currently accepted is "CHECK" which requests additional checks on the results of the basic OpenSSL certificate verification. A leading exclamation mark ("!") disables a verify-level option. The verify-level options specified at lower levels are merged with those options already specified at higher levels. CHECK is enabled by default for all TLS connections.

+++++++++++
verify-mode
+++++++++++

The verify-mode option specifies how OpenSSL verifies certificates. If no verify-mode is specified, it defaults to SSL_VERIFY_PEER, except for the Receiver Server, which defaults to SSL_VERIFY_PEER:SSL_VERIFY_FAIL_IF_NO_PEER_CERT. SSL_VERIFY_PEER has three additional flags which modify verification only for the server role: SSL_VERIFY_CLIENT_ONCE, SSL_VERIFY_FAIL_IF_NO_PEER_CERT, and SSL_VERIFY_POST_HANDSHAKE. These flags may be added to the option string using the colon (:) delimiter.

A verify-mode that specifies any of the additional flags must also specify SSL_VERIFY_PEER. YottaDB rejects a verify-mode that does not, with a `TLSINIT <../MessageRecovery/errors.html#tlsinit>`_ error for a verify-mode at the tls level, or a `TLSCONVSOCK <../MessageRecovery/errors.html#tlsconvsock>`_ error, when a process reads the configuration for its tlsid, for a verify-mode in a tlsid section. Review any existing configuration that specifies, for example, SSL_VERIFY_FAIL_IF_NO_PEER_CERT without SSL_VERIFY_PEER.

Provided SSL_VERIFY_PEER is also specified, the additional flags may also be set for the client role, where they are ignored. This allows client mode and server mode processes to share a configuration. Note that a client with SSL_VERIFY_PEER set always offers post-handshake authentication; it is up to the server to request and validate it.

SSL_VERIFY_POST_HANDSHAKE requires TLSv1.3 and OpenSSL 1.1.1 or later; specifying it with an earlier OpenSSL results in an error. For replication to use post-handshake authentication, the verify-mode in effect for the Receiver Server's tlsid must specify both SSL_VERIFY_PEER and SSL_VERIFY_POST_HANDSHAKE. To allow a Receiver Server so configured to connect to a Source Server that does not support post-handshake authentication, see `post-handshake-fallback`_.

See the man page for SSL_set_verify for details.

.. raw:: html

    <img referrerpolicy="no-referrer-when-downgrade" src="https://download.yottadb.com/AdminOpsGuide.png" />
