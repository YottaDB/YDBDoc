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
   Acculturation Guide

====================================
Acculturation Guide
====================================

Welcome to the YottaDB Acculturation Guide!

Copyright © 2017-2026 YottaDB LLC and/or its subsidiaries. All Rights Reserved.

Copyright © 2014 Fidelity National Information Services, Inc. and/or its subsidiaries. All Rights Reserved.

Permission is granted to copy, distribute and/or modify this document under the terms of the `GNU Free Documentation License <http://www.gnu.org/licenses/fdl.txt>`_, Version 1.3 or any later version published by the Free Software Foundation; with no Invariant Sections, no Front-Cover Texts and no Back-Cover Texts.

YottaDB is owned and copyrighted by `YottaDB LLC <http://yottadb.com/>`_ and is available for the GNU/Linux platforms on x86_64 and AARCH64 hardware under the terms of the `GNU Affero General Public License Version 3 <http://www.gnu.org/licenses/agpl.txt>`_. Source and binary can be downloaded from the `YottaDB project page at GitLab <https://gitlab.com/YottaDB/DB/YDB>`_. YottaDB® and Octo® are registered trademarks of YottaDB LLC.

GT.M is owned and copyrighted by `Fidelity Information Services, LLC <http://www.fisglobal.com/>`_, and is available for the x86_64 GNU/Linux platform under the terms of the `GNU Affero General Public License version 3 <http://www.gnu.org/licenses/agpl.txt>`_. Source and binary can be downloaded from the `GT.M project page at SourceForge <http://sourceforge.net/projects/fis-gtm>`_. GT.M™ is a trademark of Fidelity National Information Services, Inc.

The Linux kernel, GNU utilities, and all other software on the hard drive image are free / open source software (`FOSS <https://en.wikipedia.org/wiki/Free_and_open-source_software>`_) and available under their respective FOSS licenses. Copyrights and trademarks of all content are hereby acknowledged as being held by their owners.

Other copyrights and trademarks are the property of their respective owners.

.. contents:: Navigation

-----------------------------------
Acculturation Guide Expectations
-----------------------------------

The Acculturation Guide is a hands-on "boot camp" for those interested in the configuration, administration and operation of applications on YottaDB. This file is the script (or workbook) for the guide, consisting of the exercises below.

At the end of these exercises, you will have a basic working knowledge of the essential aspects of YottaDB Administration and Operation. While this guide alone will not by any means make you a YottaDB expert, the basic working knowledge it will give you will help you to quickly understand the concepts explained in the user documentation and put you on the path to becoming an expert.

The guide is not a course in programming with YottaDB. Familiarity with Linux® (or at least UNIX®) will allow you to move faster through the material, but is not absolutely required. If you have no experience whatsoever with Linux or UNIX, supplementary tutorial material on the side will increase your level of comfort.

At the time of writing this edition of the Acculturation Guide, the latest YottaDB release is r2.06. The text and exercises are based on multiple releases of YottaDB. While there is no material difference between the YottaDB releases used in the exercises shown below and the latest YottaDB release, the output messages you see may vary slightly from the text here.

-------------
YottaDB
-------------

`YottaDB <http://yottadb.com>`_ is a language-agnostic, `hierarchical key-value, NoSQL database <https://yottadb.com/product/how-it-works/>`_ engine developed and released by YottaDB LLC. For historical reasons, a key-value relationship such as :code:`["^Population","Belgium",13670000]` can be written as :code:`^Population("Belgium")=13670000` and referred to as a *global variable node*, with :code:`^Population` referred to as a *global variable*. The caret (:code:`"^"`) at the beginning of the variable name makes it a database reference, with the node accessible to all processes accessing the database file in which the node resides and persistent beyond the lifetime of any process. [Although not relevant to the Acculturation Guide, omitting the caret makes the variable a *local variable*, which is accessible only within a process and whose lifetime is the lifetime of the process.]

As shown in the link, the nodes of a variable can also be visualized as a tree. As variable names are case-sensitive, :code:`^Population`, :code:`^population`, and :code:`^POPULATION` are all different variables.

Software is released at `https://gitlab.com/YottaDB/DB/YDB <https://gitlab.com/YottaDB/DB/YDB>`_.

YottaDB is architected with the following objectives:

- Without compromise, the robustness, security and integrity of the information entrusted to it.
- Easy access to information in the database.
- Continuity of business - YottaDB has unique functionality for the deployment of mission-critical applications that must be available 24 hours a day, 365 days a year, with no downtime even for planned events.
- Throughput, performance and scalability to meet the needs of the largest applications.

Free support for YottaDB is available from the community on `various mailing lists and forums <https://yottadb.com/resources/communities/>`_. Support for YottaDB with assured service levels is available from YottaDB LLC on a commercial basis.

YottaDB provides:

- Full `ACID (Atomic, Consistent, Isolated, Durable) <https://en.wikipedia.org/wiki/ACID>`_ transaction semantics
- Throughput that scales to the needs of the largest applications
- Unique functionality for creating logical multi-site configurations for mission-critical applications that must always be available - including availability during upgrades that involve changes to the database schema.

.. note::

   Although the YottaDB database is language-agnostic, exercises such as those involving crash recovery and replication use M code fragments (all provided to you). The reason is that simulating a crash with an open database in a known state is relatively easy with the YottaDB direct mode, but harder with code in other languages like Go and C which do not have an interactive mode. All the code fragments are simple. The :code:`halt` command exits from YottaDB direct mode to the shell. While in the real world, unplanned events like crashes happen when the database is not at a predetermined state, for the exercises, it is easier to understand YottaDB administration and operations by simulating crashes with the database in a known state.

+++++++++++++++++++++
Historical Background
+++++++++++++++++++++

YottaDB's codebase originated in the 1980s as an implementation of the ISO standard scripting & application development language M, commonly known as `MUMPS <https://en.wikipedia.org/wiki/MUMPS>`_. While YottaDB continues to support M (we are fastidious about backward compatibility, to allow existing applications to run unchanged on newer versions of YottaDB), the codebase has been continuously used and has evolved over the last 30+ years, so that YottaDB today supports APIs in multiple languages. In the Acculturation Guide, you will see code from `Go <https://golang.org>`_, `C <https://en.wikipedia.org/wiki/C_(programming_language)>`_, `Lua <https://www.lua.org>`_, `M <../ProgrammersGuide/langfeat.html>`_, `Nim <https://nim-lang.org>`_, `Node.js <https://nodejs.org>`_, `Perl <https://www.perl.org/>`_, `Python <https://www.python.org/>`_, and `Rust <https://www.rust-lang.org/>`_ all accessing the same database. Between YottaDB and its upstream predecessor GT.M, the codebase is live at several of the largest real-time core processing systems at any bank anywhere in the world, as well as in large electronic medical record systems. YottaDB is the basis of the FOSS stack for `VistA <http://worldvista.org/AboutVistA>`_.

+++++++++++++++++++++++++++
Database Storage Philosophy
+++++++++++++++++++++++++++

One of the most important features of NoSQL databases is how they organize and store data, and the interfaces they provide to user applications. Programmers need to consider this when designing the database and the programs that use it.

In the YottaDB database there is only one universal variable type: a tree node with a string value. A node can contain a value and additional sub-nodes, to any depth. If a variable name is preceded by a "^", it is called a global, which means that the value resides in the database, and is available to all processes accessing the database; if a variable name is not preceded by a "^", then it's called a local variable, and is only available to the process instantiating the variable. See `Local and Global Variables <https://docs.yottadb.com/MultiLangProgGuide/MultiLangProgGuide.html#local-and-global-variables>`_ for more details.

The database storage philosophy is presented below with Python examples (for other languages and complete API documentation, check the `Multi-Language Programming Guide <https://docs.yottadb.com/MultiLangProgGuide/MultiLangProgGuide.html>`_).

~~~~~~
Create
~~~~~~

You can create a global or add a new element to it by simply specifying the global's name, the indices and the value:

.. parsed-literal::

   >>> **yottadb.set("^cmd", ("list", "linux",), "ls")**
   >>> **yottadb.set("^cmd", ("list", "windows",), "dir")**
   >>> **yottadb.set("^cmd", ("rename", "linux",), "mv")**
   >>> **yottadb.set("^cmd", ("rename", "windows",), "ren")**

Notice `autovivification <https://en.wikipedia.org/wiki/Autovivification>`_: the creation of lower-level elements did not require the creation of parent elements.

~~~~
Read
~~~~

To retrieve data, specify the node's path:

.. parsed-literal::

   >>> **value = yottadb.get("^cmd", ("list", "linux"))**
   >>> **print(value.decode("utf-8"))**
   ls

~~~~~~
Update
~~~~~~

A data item can be modified by simply overwriting an existing item:

.. parsed-literal::

   >>> **yottadb.set("^cmd", ("list", "linux",), "ls -lF")**

~~~~~
Check
~~~~~

For a specified node, you can query whether it has data content (1), whether it has any children (10), both (11), or neither (0).

.. parsed-literal::

   >>> **print( yottadb.data("^cmd", ("list",)) )**
   10
   >>> **print( yottadb.data("^cmd", ("list", "linux",)) )**
   1

~~~~~~~~
Traverse
~~~~~~~~

At a given hierarchy level, you can query the first element, or the sibling of a specified element:

.. parsed-literal::

   >>> **next = yottadb.subscript_next("^cmd", ("list", "linux",))**
   >>> **print(next.decode("utf-8"))**
   windows

~~~~~~
Delete
~~~~~~

To delete data, specify a node. Deleting a node deletes its content and all its children:

.. parsed-literal::

   >>> **yottadb.delete_node("^cmd", ("list", "linux"))**

++++++++++++++++++
User Documentation
++++++++++++++++++

YottaDB user documentation is organized into Manuals and Release Notes. Current YottaDB documentation is available on the `YottaDB Documentation page <https://yottadb.com/resources/documentation/>`_.

- Each software release has accompanying Release Notes to document changes between that release and its immediate predecessor, as well as release-specific information such as supported platforms. While a software release is frozen for all time, e.g., there will never be another YottaDB r1.22, release notes may be updated from time to time to correct and clarify the information within.
- Manuals are updated frequently, reflecting information that is current as of the latest software release.

----------------
Virtual Machines
----------------

**The exercises in this guide are carried out by booting guest virtual machines on your host computer**. A `virtual machine <https://en.wikipedia.org/wiki/Virtual_machine>`_ is a "computer within a computer". A guest virtual machine can run a different operating system from that of the host computer. The host computer might itself run Linux, Windows, macOS, or another operating system and the guest can run YottaDB on Linux. "Emulation" or "virtualization" software helps you set up a guest system on a host computer. On the host computer, the disk images of the Acculturation Guide look like ordinary files in the file system.

**Make sure to** :ref:`download the virtual machine <vm-download>` **before you begin the exercises.**

.. note::

   YottaDB runs very well in containers and pods, and indeed there are multiple Docker containers available to download, both with YottaDB and YottaDB bundled with VistA and other applications. We opted to use virtual machines for the exercises in the Acculturation Guide because simulating and visualizing crashes, recovery, and replication is easiest with virtual machines.

-----
Linux
-----

Linux is the common name for the GNU/Linux operating system, consisting of the GNU utilities and libraries on the Linux kernel, available across the broadest range of hardware of any operating system.

The Acculturation Guide virtual machine runs the `Debian <https://www.debian.org>`_ operating system on an x86_64 architecture.

If you are not familiar with Linux, `The Linux Command Line <https://linuxcommand.org/tlcl.php>`_ is a good place to start. Debian maintains a `page of books <https://www.debian.org/doc/books>`_ on Linux. The `Debian Wiki <https://wiki.debian.org/>`_ has useful reference information, and a paper copy of the `Debian Reference Card <https://www.debian.org/doc/manuals/refcard/>`_ (available in several languages) is useful for anyone who does not use Linux every day.

--------------
Virtualization
--------------

The virtualization software used for the examples in this document is `QEMU <https://www.qemu.org/>`_, which is available for popular computing platforms. The instructions below are for QEMU on Linux hosts. `VirtualBox <https://www.virtualbox.org/>`_ is another popular FOSS (Free and Open Source Software) virtualization application. There is also proprietary virtualization software. Even though the examples below use QEMU, you should be able to adapt them to the virtualization software of your choice.

++++++++++++
Disk Formats
++++++++++++

The Acculturation Guide is distributed as a `vmdk format <https://en.wikipedia.org/wiki/VMDK>`_ disk image file that should work with most virtualization software, both FOSS and proprietary.

.. _vm-download:

++++++++++++++++++++++++
Virtual Machine Download
++++++++++++++++++++++++

Download `Debian-13_yottadbworkshop.zip <https://docs.yottadb.com/AcculturationGuide/Debian-13_yottadbworkshop.zip>`_ and unzip it to access the disk image file :code:`Debian-13_yottadbworkshop.vmdk`.

.. _vm-config:

+++++++++++++++++++++++++++++
Virtual Machine Configuration
+++++++++++++++++++++++++++++

Virtualization software configures virtual machines either with their own IP addresses where the network connection (wired or wireless) of the host has multiple IP addresses, or, more commonly, using network address translation (NAT). In the latter case, the network connection of the host has one IP address that it presents to the outside world, but each virtual machine has an IP address in a subnet within the host (the host acts just like a home Wi-Fi access point / router).

You will need to configure your virtual machine for outbound and inbound network access. While outbound access should require no configuration to work with either type of virtual machine network connection, inbound network access in a NAT'd environment will require a TCP port on the host to be forwarded to the virtual machine for each port at which a service on the virtual machine needs to respond. For example, each virtual machine has a secure shell (ssh) server listening at port 22 for incoming connections, and you might choose to forward port 2222 on the host to port 22 on your virtual machine.

Refer to the user documentation for your virtualization software to set up virtual machine networking so that :code:`Debian-13_yottadbworkshop.vmdk` is the disk image of the virtual machine, and port 2222 on the host is forwarded to port 22 on the guest. For example, using qemu-system-x86_64 on a Linux host, the command below should work.

In examples from shell sessions, commands that you would enter are **bolded** to distinguish them from program output.

.. parsed-literal::

   **qemu-system-x86_64 -enable-kvm -cpu host -m 512 -net nic -net user,hostfwd=tcp::2222-:22,hostfwd=tcp::9080-:9080,hostfwd=tcp::1337-:1337 -hda Debian-13_yottadbworkshop.vmdk**

+++++++++++++++++++++++++++++++
Control of the Keyboard & Mouse
+++++++++++++++++++++++++++++++

When you boot a guest virtual machine, booting it "headless" (i.e., without a console - no keyboard and mouse attached) means that the host always has control of the keyboard and mouse. If it is not headless, as in the command above, it will boot with its console in a window, and ownership of the keyboard or mouse may need to toggle between the host and guest. The software you use for virtualization determines how to transfer control.

++++++++++++++++++
Terminal Emulation
++++++++++++++++++

Even when running with a console, we recommend that you boot and minimize the virtual machine, and connect to your virtual machines with terminal sessions from a terminal emulator. On Windows, you can use a terminal emulator such as `PuTTY <https://www.chiark.greenend.org.uk/~sgtatham/putty/>`_. Linux distributions and macOS include terminal emulation.

.. _acculturation-quickstart:

-----------
Quick Start
-----------

With a terminal emulator, initiate an ssh connection to port 2222 on localhost and login with user ID :code:`ydbuser` and password :code:`YottaDB Rocks!` (including a space and an exclamation point). For example, on Linux, you can use the command: :code:`ssh -p 2222 ydbuser@localhost` to connect as user :code:`ydbuser` to port 2222 on the host which is forwarded to port 22 on the guest.

.. parsed-literal::

   $ **ssh -p 2222 ydbuser@localhost**
   Linux ydbdev 6.12.85+deb13-amd64 #1 SMP PREEMPT_DYNAMIC Debian 6.12.85-1 (2026-04-30) x86_64

   The programs included with the Debian GNU/Linux system are free software;
   the exact distribution terms for each program are described in the
   individual files in /usr/share/doc/\*/copyright.

   Debian GNU/Linux comes with ABSOLUTELY NO WARRANTY, to the extent
   permitted by applicable law.
   Last login: Mon May  4 15:13:58 2026 from 10.0.2.2
   ydbuser@ydbdev:~$

As newer versions of packages are likely to have been released after the Acculturation Guide virtual machine was last released, run the following command once before using the virtual machine, to update to current versions of packages, remove old versions, and reboot to use the new packages.

.. parsed-literal::

   **sudo apt update && sudo apt -y upgrade && sudo apt -y autoremove && sudo reboot now**

You will likely be prompted for the :code:`ydbuser` password. As the command reboots the virtual machine, you will need to reconnect your ssh session.

+++++++++++++++
Install YottaDB
+++++++++++++++

- Create a temporary directory and change to it, e.g.: :code:`mkdir /tmp/tmp ; cd /tmp/tmp`
- Get the YottaDB install script: :code:`wget --quiet https://gitlab.com/YottaDB/DB/YDB/raw/master/sr_unix/ydbinstall.sh`
- Make it executable: :code:`chmod +x ydbinstall.sh`
- Run it: :code:`sudo ./ydbinstall.sh --utf8 --allplugins` (This command installs YottaDB under :code:`/usr/local/lib/`.)
- The script has a plethora of installation options, which you will not use in the Acculturation Guide. You can query it to list the options with the :code:`--help` option, e.g., :code:`./ydbinstall.sh --help`.
- :code:`ydb -version` provides a detailed report on the YottaDB build.
- After installation, set the environment variable :code:`LD_LIBRARY_PATH` in the current shell as well as in :code:`.bashrc` so that it is available to YottaDB language wrappers that need it.

  .. parsed-literal::

   ydbuser@ydbdev:~$ **mkdir /tmp/tmp ; cd /tmp/tmp**
   ydbuser@ydbdev:/tmp/tmp$ **wget --quiet https://gitlab.com/YottaDB/DB/YDB/raw/master/sr_unix/ydbinstall.sh**
   ydbuser@ydbdev:/tmp/tmp$ **chmod +x ydbinstall.sh**
   ydbuser@ydbdev:/tmp/tmp$ **sudo ./ydbinstall.sh --utf8 --allplugins**
   [sudo] password for ydbuser:
   YottaDB version r2.06 installed successfully at /usr/local/lib/yottadb/r206
   YottaDB pkg-config file installed successfully at /usr/share/pkgconfig/yottadb.pc
   Now installing YDBAIM
   Now installing YDBCurl
   Now installing YDBPosix
   Now installing YDBSodium
   Now installing YDBSupport
   Now installing YDBSyslog
   Now installing YDBEncrypt
   Now installing YDBZlib
   Now installing YDBGUI
   Now installing YDBOcto
   ydbuser@ydbdev:/tmp/tmp$ **cd**
   ydbuser@ydbdev:~$ **/usr/local/bin/ydb -version**
   YottaDB release:         r2.06
   Upstream base version:   GT.M V7.1-002
   Platform:                Linux x86_64
   Build date/time:         2026-04-22 15:55
   Build commit SHA:        06e47edece38d2534553b7df95cf756eac607e04
   Compiler:                GCC
   Compiler Version:        14.2.0
   Build Type:              Production
   ydbuser@ydbdev:~$ **export LD_LIBRARY_PATH=/usr/local/lib/yottadb/$(ls -1 /usr/local/lib/yottadb/|tail -1)**
   ydbuser@ydbdev:~$ **echo export LD_LIBRARY_PATH=/usr/local/lib/yottadb/$(ls -1 /usr/local/lib/yottadb/|tail -1) >>.bashrc**
   ydbuser@ydbdev:~$

+++++++++++
Run YottaDB
+++++++++++

~~~~~~~~~~~~~~~~~~~
Default Environment
~~~~~~~~~~~~~~~~~~~

As YottaDB needs a working environment and several environment variables to be set correctly, the :code:`ydb_env_set` script creates a working environment if one does not exist (defaulting to :code:`$HOME/.yottadb` unless the environment variable :code:`ydb_dir` points to another location), and sets up a default directory structure under it, with reasonable values for environment variables. Source :code:`/usr/local/etc/ydb_env_set`, which :code:`ydbinstall.sh` installs, to start using the currently installed YottaDB release immediately. You can query YottaDB to identify the release, e.g.,

.. parsed-literal::

   ydbuser@ydbdev:~$ **source /usr/local/etc/ydb_env_set**
   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'write $zyrelease,!'**
   YottaDB r2.06 Linux x86_64
   ydbuser@ydbdev:~$

When you set up environments in YottaDB, you will set up your own scripting, but the default is a good place to start.

.. note::

   If you shut down the virtual machine and reboot later to resume your work, remember to execute :code:`source /usr/local/etc/ydb_env_set` to set up the environment again. Saved work, including data in the database, will all be as they were before the machine was shut down.

The :code:`tree` program shows the environment that sourcing :code:`ydb_env_set` creates.

.. parsed-literal::

   ydbuser@ydbdev:~$ **tree .yottadb**
   .yottadb
   ├── V7.1-002_x86_64 -> r2.06_x86_64
   ├── r
   └── r2.06_x86_64
       ├── g
       │   ├── %ydbaim.dat
       │   ├── %ydbaim.mjl
       │   ├── %ydbocto.dat
       │   ├── %ydbocto.mjl
       │   ├── yottadb.dat
       │   ├── yottadb.gld
       │   └── yottadb.mjl
       ├── o
       │   └── utf8
       └── r

   8 directories, 7 files
   ydbuser@ydbdev:~$

We will explore the environment in more detail below.

+++++++++++++
Using YottaDB
+++++++++++++

Now that YottaDB is installed and configured, verify that the database has no nodes of the :code:`^hello` global variable:

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello" -select=hello -stdout**
   %YDB-W-NOSELECT, None of the selected variables exist -- halting
   ydbuser@ydbdev:~$

The strength of traditional M systems is the tight coupling between the M language and the database. YottaDB extends that tight coupling to a `C API <../MultiLangProgGuide/cprogram.html>`_ that connects directly to the database. Since virtually all languages can natively call C APIs, YottaDB is language-agnostic.

For some languages, there exist "wrappers" that map the C API to an API that is natural to programmers in that language. Some wrappers are developed and supported by YottaDB (e.g., Go); others are developed and supported by members of YottaDB's open source community (e.g., Node.js).

~~~~~~~~~~~~~
Access from C
~~~~~~~~~~~~~

Download the `sayhelloC.c <./sayhelloC.c>`_ program into the :code:`ydbuser` directory, compile it and run it. Notice that it has set a node in the database (the MUPIP EXTRACT command prints database contents):

.. parsed-literal::

   ydbuser@ydbdev:~$ **ls -l**
   total 0
   ydbuser@ydbdev:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloC.c**
   ydbuser@ydbdev:~$ **ls -l**
   total 4
   -rw-rw-r-- 1 ydbuser ydbuser 262 Jul  7 05:19 sayhelloC.c
   ydbuser@ydbdev:~$ **gcc $(pkg-config --libs --cflags yottadb) -o sayhelloC sayhelloC.c -lyottadb**
   ydbuser@ydbdev:~$ **ls -l**
   total 20
   -rwxrwxr-x 1 ydbuser ydbuser 15952 Jul  8 14:40 sayhelloC
   -rw-rw-r-- 1 ydbuser ydbuser   262 Jul  7 05:19 sayhelloC.c
   ydbuser@ydbdev:~$ **./sayhelloC**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  14:42:12 ZWR
   ^hello("C")="Hello, world!"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 1  max subsc len: 10  max rec len: 13  max node len: 27
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 1  max subsc len: 10  max rec len: 13  max node len: 27
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~
Access from Go
~~~~~~~~~~~~~~

`Accessing YottaDB from Go <../MultiLangProgGuide/goprogram.html>`_ requires the Go :code:`yottadb` package to be downloaded and installed, to provide a YottaDB Go wrapper. After installing the Go wrapper, you can run a test to ensure that it was installed successfully:

.. parsed-literal::

   ydbuser@ydbdev:~$ **mkdir hello-go**
   ydbuser@ydbdev:~$ **cd hello-go**
   ydbuser@ydbdev:~/hello-go$ **go mod init example.com/yottadb-hello-go**
   go: creating new go.mod: module example.com/yottadb-hello-go
   ydbuser@ydbdev:~/hello-go$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloGo.go**
   ydbuser@ydbdev:~/hello-go$ **go mod tidy**
   go: finding module for package lang.yottadb.com/go/yottadb/v2
   go: downloading lang.yottadb.com/go/yottadb/v2 v2.0.6
   go: downloading lang.yottadb.com/go/yottadb v1.2.11
   go: found lang.yottadb.com/go/yottadb/v2 in lang.yottadb.com/go/yottadb/v2 v2.0.6
   go: downloading github.com/outrigdev/goid v0.3.0
   go: downloading github.com/stretchr/testify v1.8.2
   go: downloading lang.yottadb.com/go/yottadb v1.2.8
   go: downloading github.com/davecgh/go-spew v1.1.1
   go: downloading github.com/pmezard/go-difflib v1.0.0
   go: downloading gopkg.in/yaml.v3 v3.0.1
   ydbuser@ydbdev:~/hello-go$ **go build sayhelloGo.go**
   ydbuser@ydbdev:~/hello-go$ **./sayhelloGo**
   ydbuser@ydbdev:~/hello-go$ **cd**
   ydbuser@ydbdev:~$

Notice that the Go program has set the :code:`^hello("Go")` node.

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  15:23:16 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 2  max subsc len: 11  max rec len: 36  max node len: 44
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 2  max subsc len: 11  max rec len: 36  max node len: 44
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~
Access from Lua
~~~~~~~~~~~~~~~~

YottaDB can be accessed from Lua using `YDBLua <https://gitlab.com/YottaDB/Lang/YDBLua>`_.

.. parsed-literal::

   ydbuser@ydbdev:~$ **git clone --quiet https://gitlab.com/YottaDB/Lang/YDBLua**
   ydbuser@ydbdev:~$ **cd YDBLua**
   ydbuser@ydbdev:~/YDBLua$ **sudo make install**
   ...
   ydbuser@ydbdev:~/YDBLua$ **cd**
   ydbuser@ydbdev:~$

Download the `sayhelloLua.lua <./sayhelloLua.lua>`_ program and run it. Note that it sets another node in the database.

.. parsed-literal::

   ydbuser@ydbdev:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloLua.lua**
   ydbuser@ydbdev:~$ **lua sayhelloLua.lua**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  15:41:54 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 3  max subsc len: 12  max rec len: 36  max node len: 44
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 3  max subsc len: 12  max rec len: 36  max node len: 44
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~
Access from M
~~~~~~~~~~~~~

YottaDB includes a complete language implementation for M. Download the `sayhelloM.m <./sayhelloM.m>`_ program into the :code:`.yottadb/r` directory and run it.

.. parsed-literal::

   ydbuser@ydbdev:~$ **wget --quiet --directory-prefix .yottadb/r/ https://docs.yottadb.com/AcculturationGuide/sayhelloM.m**
   ydbuser@ydbdev:~$ **yottadb -run sayhelloM**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  15:45:55 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   ^hello("M")="Привіт Світ"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 4  max subsc len: 12  max rec len: 36  max node len: 44
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 4  max subsc len: 12  max rec len: 36  max node len: 44
   ydbuser@ydbdev:~$

Notice that after running it, YottaDB has automatically compiled the source code (:code:`sayhelloM.m`) and created a file with object code (:code:`sayhelloM.o`) which it dynamically links and runs.

.. parsed-literal::

   ydbuser@ydbdev:~$ **find .yottadb -name \\*.o -exec ls -l {} \\;**
   -rw-rw-r-- 1 ydbuser ydbuser 1200 Jul  8 15:45 .yottadb/r2.06_x86_64/o/utf8/sayhelloM.o
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~~~
Access from Node.js
~~~~~~~~~~~~~~~~~~~~

YottaDB can be accessed from Node.js using `Nodem <https://github.com/dlwicksell/nodem>`_.

.. parsed-literal::

   ydbuser@ydbdev:~$ **npm install nodem**

   added 1 package in 10s
   ydbuser@ydbdev:~$ **find node_modules/nodem/ -name 'v4wNode.m' -exec cp {} $ydb_dir/r/ \\;**
   ydbuser@ydbdev:~$

Download the `sayhelloNode.js <./sayhelloNode.js>`_ example and run it. It will add another node in the database.

.. parsed-literal::

   ydbuser@ydbdev:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloNode.js**
   ydbuser@ydbdev:~$ **node sayhelloNode.js**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  16:37:35 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   ^hello("M")="Привіт Світ"
   ^hello("Node.js")="مرحبا بالعالم"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 5  max subsc len: 16  max rec len: 36  max node len: 44
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 5  max subsc len: 16  max rec len: 36  max node len: 44
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~
Access from Perl
~~~~~~~~~~~~~~~~~~

YottaDB can also be accessed from Perl, which requires the Perl :code:`yottadb` package to be downloaded and installed, to provide a YottaDB Perl wrapper.

.. parsed-literal::

   ydbuser@ydbdev:~$ **git clone --depth 1 --quiet https://gitlab.com/oesiman/yottadb-perl.git**
   ydbuser@ydbdev:~$ **cd yottadb-perl**
   ydbuser@ydbdev:~/yottadb-perl$ **perl Makefile.PL**
   Checking if your kit is complete...
   Looks good
   Warning: prerequisite JSON 2.9 not found.
   Generating a Unix-style Makefile
   Writing Makefile for YottaDB
   Writing MYMETA.yml and MYMETA.json
   ydbuser@ydbdev:~/yottadb-perl$ **make --quiet**
   AutoSplitting blib/lib/YottaDB.pm (blib/lib/auto/YottaDB)
   Running Mkbootstrap for YottaDB ()
   Manifying 1 pod document
   Manifying 2 pod documents
   ydbuser@ydbdev:~/yottadb-perl$ **sudo make --quiet install**
   Manifying 1 pod document
   Manifying 2 pod documents
   Files found in blib/arch: installing files in blib/lib into architecture dependent library tree
   Installing /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/auto/YottaDB/YottaDB.so
   Installing /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/YottaDB.pm
   Installing /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/auto/YottaDB/autosplit.ix
   Installing /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/YottaDB/Tie.pm
   Installing /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/YottaDB/Lock.pm
   Installing /usr/local/man/man1/ydb_json_import.1p
   Installing /usr/local/man/man3/YottaDB::Lock.3pm
   Installing /usr/local/man/man3/YottaDB.3pm
   Installing /usr/local/bin/ydb_json_import
   Appending installation info to /usr/local/lib/x86_64-linux-gnu/perl/5.40.1/perllocal.pod
   ydbuser@ydbdev:~/yottadb-perl$ **cd**
   ydbuser@ydbdev:~$

Download the `sayhelloPerl.pl <./sayhelloPerl.pl>`_ program into the :code:`ydbuser` directory, change its access permissions to make it executable and run it.

.. parsed-literal::

   ydbuser@ydbdev:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloPerl.pl**
   ydbuser@ydbdev:~$ **chmod +x sayhelloPerl.pl**
   ydbuser@ydbdev:~$ **./sayhelloPerl.pl**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  16:48:59 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   ^hello("M")="Привіт Світ"
   ^hello("Node.js")="مرحبا بالعالم"
   ^hello("Perl")="Grüẞ Gott Welt"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 6  max subsc len: 16  max rec len: 36  max node len: 44
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 6  max subsc len: 16  max rec len: 36  max node len: 44
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~~
Access from Python
~~~~~~~~~~~~~~~~~~~

YottaDB can be accessed from Python, by downloading and installing the YottaDB wrapper for Python, `YDBPython <https://gitlab.com/YottaDB/Lang/YDBPython>`_ from PyPI.

.. parsed-literal::

   ydbuser@ydbdev:~$ **python3 -m venv .venv**
   ydbuser@ydbdev:~$ **source .venv/bin/activate**
   (.venv) ydbuser@ydbdev:~$ **pip --quiet install yottadb**
   (.venv) ydbuser@ydbdev:~$

Download the `sayhelloPython.py <./sayhelloPython.py>`_ program into the :code:`ydbuser` directory and run it.

.. parsed-literal::

   (.venv) ydbuser@ydbdev:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/sayhelloPython.py**
   (.venv) ydbuser@ydbdev:~$ **python3 sayhelloPython.py**
   (.venv) ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  16:53:07 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   ^hello("M")="Привіт Світ"
   ^hello("Node.js")="مرحبا بالعالم"
   ^hello("Perl")="Grüẞ Gott Welt"
   ^hello("Python")="नमस्ते दुनिया"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 7  max subsc len: 16  max rec len: 37  max node len: 48
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 7  max subsc len: 16  max rec len: 37  max node len: 48
   (.venv) ydbuser@ydbdev:~$ **deactivate**
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~
Access from Rust
~~~~~~~~~~~~~~~~~~

YottaDB can also be accessed from Rust, using the YottaDB wrapper for Rust, `YDBRust <https://gitlab.com/YottaDB/Lang/YDBRust>`_. First install Rust:

.. parsed-literal::

   ydbuser@ydbdev:~$ **curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh**
   info: downloading installer
   warn: It looks like you have an existing rustup settings file at:
   warn: /home/ydbuser/.rustup/settings.toml
   warn: Rustup will install the default toolchain as specified in the settings file,
   warn: instead of the one inferred from the default host triple.

   Welcome to Rust!

   This will download and install the official compiler for the Rust
   programming language, and its package manager, Cargo.

   Rustup metadata and toolchains will be installed into the Rustup
   home directory, located at:

     /home/ydbuser/.rustup

   This can be modified with the RUSTUP_HOME environment variable.

   The Cargo home directory is located at:

     /home/ydbuser/.cargo

   This can be modified with the CARGO_HOME environment variable.

   The cargo, rustc, rustup and other commands will be added to
   Cargo's bin directory, located at:

     /home/ydbuser/.cargo/bin

   This path will then be added to your PATH environment variable by
   modifying the profile files located at:

     /home/ydbuser/.profile
     /home/ydbuser/.bashrc
     /home/ydbuser/.tcshrc

   You can uninstall at any time with rustup self uninstall and
   these changes will be reverted.

   Current installation options:


      default host triple: x86_64-unknown-linux-gnu
	default toolchain: stable (default)
		  profile: default
     modify PATH variable: yes

   1) Proceed with standard installation (default - just press enter)
   2) Customize installation
   3) Cancel installation
   > **Press ENTER here**

   info: profile set to default
   info: default host triple is x86_64-unknown-linux-gnu
   info: syncing channel updates for stable-x86_64-unknown-linux-gnu
   info: latest update on 2026-07-16 for version 1.97.1 (8bab26f4f 2026-07-14)
   info: downloading 6 components
	   cargo installed                       10.63 MiB
	  clippy installed                        4.71 MiB
       rust-docs installed                       22.73 MiB
	rust-std installed                       28.71 MiB
	   rustc installed                       77.30 MiB
	 rustfmt installed                        2.06 MiB
   info: default toolchain set to stable-x86_64-unknown-linux-gnu

     stable-x86_64-unknown-linux-gnu installed - rustc 1.97.1 (8bab26f4f 2026-07-14)


   Rust is installed now. Great!

   To get started you may need to restart your current shell.
   This would reload your PATH environment variable to include
   Cargo's bin directory ($HOME/.cargo/bin).

   To configure your current shell, you need to source
   the corresponding env file under $HOME/.cargo.

   This is usually done by running one of the following (note the leading DOT):
   . "$HOME/.cargo/env"            # For sh/bash/zsh/ash/dash/pdksh
   source "$HOME/.cargo/env.fish"  # For fish
   source "~/.cargo/env.nu"  # For nushell
   source "$HOME/.cargo/env.tcsh"  # For tcsh
   . "$HOME/.cargo/env.ps1"        # For pwsh
   source "$HOME/.cargo/env.xsh"   # For xonsh
   ydbuser@ydbdev:~$

Set up the Rust environment in the current shell:

.. parsed-literal::

   ydbuser@ydbdev:~$ **source $HOME/.cargo/env**

Download and run the `sayhello_rust.rs <./sayhello_rust.rs>`_ example, which will add another node in the database:

.. parsed-literal::

   ydbuser@ydbdev:~$ **cargo new --quiet sayhello_rust**
   ydbuser@ydbdev:~$ **cd sayhello_rust/**
   ydbuser@ydbdev:~/sayhello_rust$ **echo 'yottadb = "2.0.0"' >> Cargo.toml**
   ydbuser@ydbdev:~/sayhello_rust$ **curl --silent --output src/main.rs https://docs.yottadb.com/AcculturationGuide/sayhello_rust.rs**
   ydbuser@ydbdev:~/sayhello_rust$ **cargo run --quiet**
   ydbuser@ydbdev:~/sayhello_rust$ **cd**
   ydbuser@ydbdev:~$ **mupip extract -format=zwr -label="Hello label" -select=hello -stdout**
   Hello label UTF-8
   08-JUL-2026  16:59:15 ZWR
   ^hello("C")="Hello, world!"
   ^hello("Go")="สวัสดีชาวโลก"
   ^hello("Lua")="Hallo Wereld"
   ^hello("M")="Привіт Світ"
   ^hello("Node.js")="مرحبا بالعالم"
   ^hello("Perl")="Grüẞ Gott Welt"
   ^hello("Python")="नमस्ते दुनिया"
   ^hello("Rust")="ハローワールド"
   %YDB-I-RECORDSTAT, ^hello:	  Key cnt: 8  max subsc len: 16  max rec len: 37  max node len: 48
   %YDB-I-RECORDSTAT, TOTAL:	  Key cnt: 8  max subsc len: 16  max rec len: 37  max node len: 48
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Many Languages, One Database
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

As you can see from the above, the same database has been updated by native code in different languages. Multiple concurrent processes written in different languages can share a single database, as you will see in the :ref:`Backup <backup>` exercise.

~~~~~~~~~~~~~~~~~~~~~~~~~
Access from SQL via Octo®
~~~~~~~~~~~~~~~~~~~~~~~~~

|Octo| is a SQL engine. Although you can use it just as you would any ordinary relational database, its power comes from the flexible ways that you can map YottaDB key-value tuples to tables that you can query using SQL.

.. |Octo| raw:: html

   <a href="https://docs.yottadb.com/Octo/" target="_blank" rel="noopener">Octo</a>

The :code:`--allplugins` option of the :code:`ydbinstall.sh` script used above installs, or updates, Octo and any needed dependencies. :code:`source /usr/local/etc/ydb_env_set` also sets up the YottaDB environment variables required by Octo, when Octo is installed.

You can run Octo from the terminal with the :code:`octo` command.

The Northwind dataset, available in the `YDBOcto <https://gitlab.com/YottaDB/DBMS/YDBOcto>`_ repository, has dummy data you can use. You can use this dataset by downloading it and loading it into Octo. The :code:`northwind.zwr` file has the raw data, and the :code:`northwind.sql` file maps the raw data to SQL tables.

.. parsed-literal::

   ydbuser@ydbdev:~$ **source /usr/local/etc/ydb_env_set**
   ydbuser@ydbdev:~$ **curl --silent --output northwind.zwr https://gitlab.com/YottaDB/DBMS/YDBOcto/-/raw/master/tests/fixtures/northwind.zwr**
   ydbuser@ydbdev:~$ **mupip load northwind.zwr**
   YottaDB MUPIP EXTRACT UTF-8
   21-SEP-2018  14:55:45 ZWR
   Beginning LOAD at record number: 3

   LOAD TOTAL		Key Cnt: 932  Max Subsc Len: 18  Max Data Len: 458
   %YDB-I-LOADRECCNT, Last EXTRACT record processed by LOAD: 942
   ydbuser@ydbdev:~$ **curl --silent --output northwind.sql https://gitlab.com/YottaDB/DBMS/YDBOcto/-/raw/master/tests/fixtures/northwind.sql**
   ydbuser@ydbdev:~$ **octo --input-file northwind.sql**
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   CREATE TABLE
   ydbuser@ydbdev:~$

You can now query the Northwind database from within the VM using the ``octo`` command from your terminal. Here is a sample query you can run in Octo to confirm that the data was correctly loaded:

.. parsed-literal::

   ydbuser@ydbdev:~$ **octo**
   OCTO>\ **select distinct employees.\* from employees inner join nwOrders on employees.employeeid = nwOrders.employeeid order by employees.employeeid limit 5;**
   employeeid|lastname|firstname|birthdate|photo|notes
   1|Davolio|Nancy|1968-12-08|EmpID1.pic|Education includes a BA in psychology from Colorado State University. She also completed (The Art of the Cold Call). Nancy is a member of 'Toastmasters International'.
   2|Fuller|Andrew|1952-02-19|EmpID2.pic|Andrew received his BTS commercial and a Ph.D. in international marketing from the University of Dallas. He is fluent in French and Italian and reads German. He joined the company as a sales representative, was promoted to sales manager and was then named vice president of sales. Andrew is a member of the Sales Management Roundtable, the Seattle Chamber of Commerce, and the Pacific Rim Importers Association.
   3|Leverling|Janet|1963-08-30|EmpID3.pic|Janet has a BS degree in chemistry from Boston College). She has also completed a certificate program in food retailing management. Janet was hired as a sales associate and was promoted to sales representative.
   4|Peacock|Margaret|1958-09-19|EmpID4.pic|Margaret holds a BA in English literature from Concordia College and an MA from the American Institute of Culinary Arts. She was temporarily assigned to the London office before returning to her permanent post in Seattle.
   5|Buchanan|Steven|1955-03-04|EmpID5.pic|Steven Buchanan graduated from St. Andrews University, Scotland, with a BSC degree. Upon joining the company as a sales representative, he spent 6 months in an orientation program at the Seattle office and then returned to his permanent post in London, where he was promoted to sales manager. Mr. Buchanan has completed the courses 'Successful Telemarketing' and 'International Sales Management'. He is fluent in French.
   (5 rows)
   OCTO>

If Octo was correctly installed and the data correctly loaded, then Octo will output five data rows for this query. Admittedly, the raw output is not very pretty, but it is the raw output. To exit the Octo prompt, you can enter the command ``\q``, CTRL-C, or CTRL-D.

You can also connect to the Octo installation on the virtual machine from your host machine by using the ``rocto`` remote Octo server. To do this, first create a new remote user using the ``%ydboctoAdmin`` Octo administration tool, e.g.:

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run %ydboctoAdmin add user ydbuser**
   Enter password for user ydbuser: **<- Enter password here**
   Re-enter password for user ydbuser: **<- Re-enter password here**
   Successfully added user: "ydbuser" with "readonly" permissions
   ydbuser@ydbdev:~$

You will be prompted to enter a password for the new user.

Once you've created a new remote Octo user, run the ``rocto`` command in the terminal of the virtual machine. This will start ``rocto``, which will listen on port 1337 by default.

Then, from the host machine, connect to the ``rocto`` server using the PostgreSQL CLI client, ``psql``; see below.

.. parsed-literal::

   $ **psql --username=ydbuser --host=localhost --port 1337**
   Password for user ydbuser: **<- Enter the password you created**
   psql (18.4, server 13.0.0)
   Type "help" for help.

   ydbuser=# select distinct employees.* from employees inner join nwOrders on employees.employeeid = nwOrders.employeeid order by employees.employeeid limit 5;
    employeeid | lastname  | firstname | birthdate  |   photo    |                                                                                                                                                                                                                notes
   ------------+-----------+-----------+------------+------------+--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
	     1 | Davolio   | Nancy     | 1968-12-08 | EmpID1.pic | Education includes a BA in psychology from Colorado State University. She also completed (The Art of the Cold Call). Nancy is a member of 'Toastmasters International'.
	     2 | Fuller    | Andrew    | 1952-02-19 | EmpID2.pic | Andrew received his BTS commercial and a Ph.D. in international marketing from the University of Dallas. He is fluent in French and Italian and reads German. He joined the company as a sales representative, was promoted to sales manager and was then named vice president of sales. Andrew is a member of the Sales Management Roundtable, the Seattle Chamber of Commerce, and the Pacific Rim Importers Association.
	     3 | Leverling | Janet     | 1963-08-30 | EmpID3.pic | Janet has a BS degree in chemistry from Boston College). She has also completed a certificate program in food retailing management. Janet was hired as a sales associate and was promoted to sales representative.
	     4 | Peacock   | Margaret  | 1958-09-19 | EmpID4.pic | Margaret holds a BA in English literature from Concordia College and an MA from the American Institute of Culinary Arts. She was temporarily assigned to the London office before returning to her permanent post in Seattle.
	     5 | Buchanan  | Steven    | 1955-03-04 | EmpID5.pic | Steven Buchanan graduated from St. Andrews University, Scotland, with a BSC degree. Upon joining the company as a sales representative, he spent 6 months in an orientation program at the Seattle office and then returned to his permanent post in London, where he was promoted to sales manager. Mr. Buchanan has completed the courses 'Successful Telemarketing' and 'International Sales Management'. He is fluent in French.
   (5 rows)

   ydbuser=#

A query gives the same results from :code:`octo` and :code:`psql`.

~~~~~~~~~~~~~~~~~~~~~~~
GUI Access from the Web
~~~~~~~~~~~~~~~~~~~~~~~

You can access and manage YottaDB using a graphical user interface (GUI) via the `YDBGUI <https://gitlab.com/YottaDB/UI/YDBGUI>`_ web application. The :code:`--allplugins` option of the :code:`ydbinstall` / :code:`ydbinstall.sh` script installs, or updates, the GUI and needed dependencies. :code:`source /usr/local/etc/ydb_env_set` sets up the YottaDB environment variables required by the GUI.

Start YDBGUI with:

.. parsed-literal::

   **yottadb -run %ydbgui**

This will run YDBGUI at the default port of 9080. Since port 9080 on the host machine is forwarded to this port on the VM, you can now access YDBGUI **from the host machine** by navigating your web browser to `http://localhost:9080 <http://localhost:9080/>`_. You should see something like this:

.. image:: main-screen.png

To specify a different port or do additional configuration, please see the YDBGUI README on the `YDBGUI project page <https://gitlab.com/YottaDB/UI/YDBGUI>`_.

---------------------------
Journaling & Crash Recovery
---------------------------

You must journal any database files whose integrity you care about. Conversely, you need not journal any database file that you are prepared to delete & re-create in the event of an unclean shutdown, like a system crash.

YottaDB uses journaling (called "logging" by some databases) to restore data integrity and provide continuity of business after an unplanned event such as a system crash. There are two switches to control journaling - ENABLE / DISABLE and ON / OFF. Enabling or disabling journaling requires standalone (exclusive) access to the database. Turning journaling on and off can be done when a database region with journaling enabled is in use. Conceptually, once journaling is enabled, it can be turned on for normal use, and turned off for maintenance (e.g., loading new data, or purging old data - in an unreplicated region, the need is determined by the application and not by YottaDB).

In these exercises, you will crash your virtual machine and then recover the database. How you crash the virtual machine depends on the virtualization software. If you are following along with this guide, you can crash the virtual machine with :code:`kill -9` on its QEMU process, identifying it by its disk image so that other virtual machines are not affected; more specifically:

.. parsed-literal::

   $ **pkill -9 -f 'qemu.*Debian-13_yottadbworkshop.vmdk'**
   $

When I run the virtual machine for the journaling exercise, I have another terminal open where I can run the above command to crash the virtual machine.

In the first exercise, you will simply crash the machine, reboot it, source :code:`ydb_env_set` and see that it recovers the database. Since the objective of this Acculturation Guide is to help you learn the underlying administration and operation of the database, the second exercise has you using the underlying commands.

+++++++++++++++++++++++++++++++++++++++++++++++
Exercise 1 - Recovery Using :code:`ydb_env_set`
+++++++++++++++++++++++++++++++++++++++++++++++

Assuming you used :code:`source /usr/local/etc/ydb_env_set` to set up your environment, run the command below that updates the database in a loop, and crash the virtual machine while it is running. Let the loop run for a minute or more before you crash the virtual machine. Except when YottaDB commits an ACID transaction, Linux writes updated data to disk some seconds after a process updates it, and YottaDB recovers only updates that were written to the journal file on disk before the crash. If you crash the virtual machine within a few seconds of starting the loop, recovery may find no updates at all, and the command below that displays the last update reports a NULSUBSC error because :code:`^time` has no nodes. Even with a longer run, expect the last few seconds of updates before the crash to be lost.

.. note::

   For those who are not familiar with M, `$horolog <../ProgrammersGuide/isv.html#horolog>`_ is a comma separated string consisting of the number of days since December 31, 1840, and the number of seconds since midnight in the time zone of the process, and `$zdate() <../ProgrammersGuide/functions.html#zdate>`_ converts $horolog format timestamps to friendlier formats. `%XCMD <../ProgrammersGuide/utility.html#xcmd>`_ is a utility that allows you to run M commands from the shell.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'for i=1:1  set ^time(i)=$zdate($horolog,"DAY, MON DD, YYYY 24:60:SS") write i," ",^time(i),! hang .1'**
   1 THU, JUL 09, 2026 14:02:35
   2 THU, JUL 09, 2026 14:02:35
   3 THU, JUL 09, 2026 14:02:35
   4 THU, JUL 09, 2026 14:02:35
   5 THU, JUL 09, 2026 14:02:35
   6 THU, JUL 09, 2026 14:02:35
   ...
   31 THU, JUL 09, 2026 14:02:38
   32 THU, JUL 09, 2026 14:02:38
   33 THU, JUL 09, 2026 14:02:38
   Connection to localhost closed by remote host.
   Connection to localhost closed.
   $

Since I was connected to the virtual machine with an :code:`ssh` session, when the virtual machine was killed, the connection was terminated and I was returned to the shell on my host.

Boot the crashed virtual machine, login again, and run :code:`source /usr/local/etc/ydb_env_set`. Prior to setting up your environment, it recovers the database, and you can see the last database update before the system crash.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'set i=$order(^time(""),-1) write i," ",^time(i),!'**
   31 THU, JUL 09, 2026 14:02:38
   ydbuser@ydbdev:~$

++++++++++++++++++++++++++++++++++
Exercise 2 - Recovery From Scratch
++++++++++++++++++++++++++++++++++

As sourcing the :code:`ydb_env_set` file does all the setup that you need, and recovers the database, you will not learn the underlying operation of the database if you use it. In this exercise, you will create a small file that explicitly sets environment variables. The exercise has two parts: preparing the directory for the exercise, to be done once, and then crashing and recovery, which you can do as often as you want.

~~~~~~~~~~~
Preparation
~~~~~~~~~~~

Start with a clean environment. Either log out and log back in, or :code:`source /usr/local/etc/ydb_env_unset`.

.. parsed-literal::

   ydbuser@ydbdev:~$ **env | grep ^ydb # Notice how many ydb\* environment variables are set by ydb_env_set**
   ydb_xc_sodium=/usr/local/lib/yottadb/r206/plugin/sodium.xc
   ydb_dist=/usr/local/lib/yottadb/r206
   ydb_log=/tmp/yottadb/r2.06_x86_64
   ydb_repl_instance=/home/ydbuser/.yottadb/r2.06_x86_64/g/yottadb.repl
   ydb_rel=r2.06_x86_64
   ydb_xc_gtmzlib=/usr/local/lib/yottadb/r206/plugin/gtmzlib.xc
   ydb_routines=/home/ydbuser/.yottadb/r2.06_x86_64/o/utf8*(/home/ydbuser/.yottadb/r2.06_x86_64/r /home/ydbuser/.yottadb/r) /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbaim.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbgui.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbmwebserver.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbocto.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbposix.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbsupport.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbsyslog.so /usr/local/lib/yottadb/r206/plugin/o/utf8/_ydbzlib.so /usr/local/lib/yottadb/r206/utf8/libyottadbutil.so
   ydb_chset=UTF-8
   ydb_procstuckexec=/usr/local/lib/yottadb/r206/yottadb -run %YDBPROCSTUCKEXEC
   ydb_readline=1
   ydb_xc_ydbposix=/usr/local/lib/yottadb/r206/plugin/ydbposix.xc
   ydb_tmp=/tmp/yottadb/r2.06_x86_64
   ydb_xc_libcurl=/usr/local/lib/yottadb/r206/plugin/libcurl.xc
   ydb_gbldir=/home/ydbuser/.yottadb/r2.06_x86_64/g/yottadb.gld
   ydb_unset_975=ydb_dir gtmdir ydb_rel gtmver ydb_chset gtm_chset LC_ALL ydb_icu_version gtm_icu_version ydb_dist gtm_dist ydb_repl_instance gtm_repl_instance ydb_retention gtm_retention ydb_readline ydb_tmp gtm_tmp ydb_log gtm_log ydb_gbldir gtmgbldir ydb_routines gtmroutines ydb_etrap gtm_etrap ydb_procstuckexec gtm_procstuckexec ydb_xc_gtmzlib GTM_XC_gtmzlib ydb_xc_libcurl GTM_XC_libcurl ydb_xc_sodium GTM_XC_sodium ydb_xc_ydbposix GTM_XC_ydbposix ydb_sav_975_PATH
   ydb_etrap=Write:(0=$STACK) "Error occurred: ",$ZStatus,!
   ydb_icu_version=76
   ydb_retention=42
   ydb_dir=/home/ydbuser/.yottadb
   ydb_sav_975_PATH=/home/ydbuser/.cargo/bin:/usr/local/bin:/usr/bin:/bin:/usr/local/games:/usr/games
   ydbuser@ydbdev:~$ **source /usr/local/etc/ydb_env_unset**
   ydbuser@ydbdev:~$ **env | grep ^ydb # Notice that sourcing ydb_env_unset unsets all those set by ydb_env_set**
   ydbuser@ydbdev:~$

.. note::

   :code:`ydb_unset_975` and :code:`ydb_sav_975_PATH` above are used when sourcing the :code:`ydb_env_unset` file to restore environment variables set by sourcing :code:`ydb_env_set`; 975 is the pid of the shell. Sourcing :code:`/usr/local/etc/ydb_env_unset` unsets the environment variables set by sourcing :code:`/usr/local/etc/ydb_env_set` **as long as they are both executed by the same shell process.** While :code:`ydb_env_set` and :code:`ydb_env_unset` are good resources when you initially start with YottaDB, once you get to a certain level of expertise, or once an application reaches a certain level of complexity, you may need to write your own scripting.

Create a directory named :code:`jnlex` (for journaling exercises), or other preferred name. Create a file to source, :code:`jnlex/jnlex_env` in the example here, that sets required environment variables and convenient aliases (:code:`nano` and :code:`vi` editors are installed on the virtual machine; you can install your preferred editor: for example, to install a character-mode emacs, run :code:`sudo apt --yes install emacs-nox`).

.. parsed-literal::

   **export ydb_dist=$(dirname $(realpath /usr/local/bin/ydb))**
   **export ydb_routines=". $ydb_dist/libyottadbutil.so"**
   **export ydb_dir=$HOME/jnlex**
   **export ydb_gbldir=$ydb_dir/yottadb.gld**
   **export ydb_chset=M**
   **export ydb_readline=1**
   **alias yottadb=$ydb_dist/yottadb**
   **alias mupip=$ydb_dist/mupip**

Create a global directory with the Global Directory Editor (GDE) utility (see :ref:`gbl-dir-gbl-var` below), and a database file. Turn on journaling for the database file.

.. parsed-literal::

   ydbuser@ydbdev:~$ **source jnlex/jnlex_env**
   ydbuser@ydbdev:~$ **yottadb -run GDE**
   %GDE-I-GDUSEDEFS, Using defaults for Global Directory
	   /home/ydbuser/jnlex/yottadb.gld

   GDE> **change -segment DEFAULT -file=$HOME/jnlex/yottadb.dat**
   GDE> **exit**
   %GDE-I-VERIFY, Verification OK

   %GDE-I-GDCREATE, Creating Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   ydbuser@ydbdev:~$ **mupip create**
   %YDB-I-DBFILECREATED, Database file /home/ydbuser/jnlex/yottadb.dat created
   ydbuser@ydbdev:~$ **mupip set -journal="enable,on,before" -region DEFAULT**
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/yottadb.mjl created for region DEFAULT with BEFORE_IMAGES
   %YDB-I-JNLSTATE, Journaling state for region DEFAULT is now ON
   ydbuser@ydbdev:~$

~~~~~~~~~~~~~~~~~~~~~
Crashing and Recovery
~~~~~~~~~~~~~~~~~~~~~

Run the simulated application, and then crash the virtual machine while the application is running, just as in the previous exercise.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'for i=1:1  set ^time(i)=$zdate($horolog,"DAY, MON DD, YYYY 24:60:SS") write i," ",^time(i),! hang .1'**
   1 THU, JUL 09, 2026 14:09:36
   2 THU, JUL 09, 2026 14:09:36
   3 THU, JUL 09, 2026 14:09:36
   4 THU, JUL 09, 2026 14:09:37
   5 THU, JUL 09, 2026 14:09:37
   6 THU, JUL 09, 2026 14:09:37
   ...
   31 THU, JUL 09, 2026 14:09:39
   32 THU, JUL 09, 2026 14:09:39
   33 THU, JUL 09, 2026 14:09:39
   Connection to localhost closed by remote host.
   Connection to localhost closed.
   $

Boot the crashed virtual machine, source :code:`jnlex/jnlex_env` and attempt to access the data. Note the error because the database was not cleanly shut down.

.. parsed-literal::

   ydbuser@ydbdev:~$ **source jnlex/jnlex_env**
   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'set i=$order(^time(""),-1) write i," ",^time(i),!'**
   %YDB-E-REQRECOV, Error accessing database /home/ydbuser/jnlex/yottadb.dat.  Must be recovered on cluster node ydbdev.
   %YDB-I-TEXT, Error with database control shmctl
   %SYSTEM-E-ENO22, Invalid argument
   ydbuser@ydbdev:~$

Now recover the database, and note that the database update you made is in the database.

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip journal -recover -backward "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Thu Jul  9 14:13:06 2026
   %YDB-I-MUJNLSTAT, Backward processing started at Thu Jul  9 14:13:06 2026
   %YDB-I-MUJNLSTAT, Before image applying started at Thu Jul  9 14:13:06 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026190141306
   %YDB-I-MUJNLSTAT, Forward processing started at Thu Jul  9 14:13:07 2026
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Recover successful
   %YDB-I-MUJNLSTAT, End processing at Thu Jul  9 14:13:07 2026
   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'set i=$order(^time(""),-1) write i," ",^time(i),!'**
   10 THU, JUL 09, 2026 14:09:37
   ydbuser@ydbdev:~$

Notice that the recovery renamed the previous journal file (from :code:`yottadb.mjl` to :code:`yottadb.mjl_2026190141306` - :code:`2026190141306` is a timestamp representing 14:13:06 on the 190\ :sup:`th`\  day of 2026 - i.e., July 9), and created a new journal file :code:`yottadb.mjl`.

.. note::

   Since the code accessing the database is not using YottaDB's `ACID transactions <../ProgrammersGuide/langfeat.html#transaction-processing>`_, the data recovered is the last update that was written to the journal file and "hardened" to the underlying storage by Linux. Also, the virtual disk of the virtual machine is a file on the host and hardened to its underlying storage some time after it is hardened by the virtual machine. If a virtual machine or container is used in a production environment, it should be configured so that a call to the standard C library function :code:`sync()` on the guest hardens the write on the host.

Practice crashing the virtual machine with an open database several times until you get the hang of recovery after a crash.

For a visualization of journaling, look at the animation at the beginning of `Chapter 6: YottaDB Journaling <../AdminOpsGuide/ydbjournal.html#journal-files>`_ in the Administration and Operations Guide.

.. _gbl-dir-gbl-var:

--------------------------------------------
Global Directories Point to Global Variables
--------------------------------------------

Global variables reside in database files. Given a person's name, a telephone directory helps you find the person by giving you their phone number, and sometimes their address as well. Analogously, a global directory helps a YottaDB process find a global variable node by identifying the database file where that node resides. *While the most common, and efficient, use case has an entire global variable residing in a database file, YottaDB permits subtrees of a global variable to reside in different database files.*

The global directory is a binary file pointed to by the intrinsic special variable :code:`$zgbldir` (an *intrinsic special variable* or ISV starts with a :code:`$` and names are case-insensitive). At process startup, :code:`$zgbldir` is initialized from the environment variable :code:`ydb_gbldir`; a process may change global directories as it executes by setting :code:`$zgbldir` to different global directory files.

The GDE utility program (invoked from the shell with :code:`yottadb -run ^GDE`) is used to manage global directories.

.. note::

   The input to GDE can be a text file. In a production environment, YottaDB recommends that text files be used to define database configurations, and that these text files be put under version control.

Although there is a `GUI <https://gitlab.com/YottaDB/UI/YDBGUI>`_, for the Acculturation Guide we will use GDE interactively, as the guide is intended to develop low-level YottaDB skills.

In YottaDB, sets of M global variables (Names or Namespaces) are mapped to Regions that define properties relating to the M global. Each Region is mapped to a Segment that defines properties relating to the file system. Consider the example in the figure below:

.. image:: globaldir.svg

In this example, there are four M global variables that we would like to separate from the rest (e.g., for purposes of sharing globals between applications, or for reasons of protection - perhaps they contain special information, so that only mammalogists are to have access to globals ^Horse and ^Platypus, and only carcinologists are to have access to globals ^Crab and ^Lobster). This is accomplished by creating five Namespaces (note that a Namespace can contain single variables, as in this example, or a range of global variables, e.g., everything starting with ^A through ^Horse). There is always a default (:code:`*`) Namespace.

One or more Namespaces are mapped to a Region. All global variables in a Region share a common set of M global variable properties, such as the maximum record length, whether null subscripts are permitted, etc. In this case ^Horse and ^Platypus are mapped to the Region MAMMALS, whereas ^Crab and ^Lobster are mapped to the Region CRUSTACEANS. The default Namespace * is mapped to a Region called DEFAULT.

Each Region is mapped to a Segment. Just as a Region defines properties pertaining to M global variables, the Segment defines properties pertaining to the database file for that Region, such as the file name, the initial allocation, number of global buffers, etc. The database file is just an ordinary file in the file system of the underlying operating system.

Each database file can have a single active journal file. A journal file can be linked to its predecessor to form a chain of journal files. For example, in the :code:`jnlex` directory where we practiced crash-recovery:

.. parsed-literal::

   ydbuser@ydbdev:~$ **ls -l jnlex/\*.mjl**
   -rw-rw-rw- 1 ydbuser ydbuser 69632 Jul  9 14:39 jnlex/yottadb.mjl
   -rw-rw-rw- 1 ydbuser ydbuser 73728 Jul  9 14:02 jnlex/yottadb.mjl_2026190140936
   -rw-rw-rw- 1 ydbuser ydbuser 69632 Jul  9 14:13 jnlex/yottadb.mjl_2026190141306
   -rw-rw-rw- 1 ydbuser ydbuser 69632 Jul  9 14:29 jnlex/yottadb.mjl_2026190142955
   -rw-rw-rw- 1 ydbuser ydbuser 73728 Jul  9 14:34 jnlex/yottadb.mjl_2026190143541
   -rw-rw-rw- 1 ydbuser ydbuser 69632 Jul  9 14:35 jnlex/yottadb.mjl_2026190143753
   -rw-rw-rw- 1 ydbuser ydbuser 69632 Jul  9 14:39 jnlex/yottadb.mjl_2026190143914
   ydbuser@ydbdev:~$

The active journal file :code:`yottadb.mjl` has an internal link to :code:`yottadb.mjl_2026190143914` which has a link to its predecessor :code:`yottadb.mjl_2026190143753` and so on.

The intrinsic special variable `$zgbldir <../ProgrammersGuide/isv.html#zgbldir>`_ points a YottaDB process to the global directory. $zgbldir is initialized from the environment variable `ydb_gbldir <../AdminOpsGuide/basicops.html#ydb-gbldir>`_ at process startup, but it can be modified by the process during execution.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run %XCMD 'write $zgbldir,!'**
   /home/ydbuser/jnlex/yottadb.gld
   ydbuser@ydbdev:~$

GDE is used to view and manipulate global directories.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run GDE**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   %GDE-I-VERIFY, Verification OK


   GDE>

You can use the :code:`show` command to examine Namespaces, Regions and Segments.

.. parsed-literal::

   GDE> **show -name**

	    *** NAMES ***
    Global                             Region
    ------------------------------------------------------------------------------
    *                                  DEFAULT
   GDE>

In this case, there is only one Namespace, the default. There is also only one Region, DEFAULT. Region and Segment names are case insensitive, but Namespaces are case sensitive, since M variable names are case sensitive.

.. parsed-literal::

   GDE> **show -region**

				   *** REGIONS ***
												  Std      Inst
				    Dynamic                          Def      Rec   Key Null      Null     Freeze Qdb   Epoch              LOCK
    Region                          Segment                         Coll     Size  Size Subs      Coll Jnl on Err Rndwn Taper AutoDB Stats Crit
    -------------------------------------------------------------------------------------------------------------------------------------------
    DEFAULT                         DEFAULT                            0      256    64 NEVER     Y    N   N      N     Y     N      Y     Sep
   GDE>

Notice the Region parameters - review them in the `Region Qualifiers section of the Administration and Operations Guide <../AdminOpsGuide/gde.html#region-qualifiers>`_. Since there is one Region, there is also one Segment, also called DEFAULT. (Although the Region and Segment names can be different, it is good practice to keep them the same.)

.. parsed-literal::

   GDE> **show -segment**

				   *** SEGMENTS ***
    Segment                         File (def ext: .dat)Acc Typ Block      Alloc Exten     Options
    ----------------------------------------------------------------------------------------------
    DEFAULT                         $HOME/jnlex/yottadb.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    GDE>

Notice how the database file is defined using the environment variable $HOME. Using environment variables allows multiple processes to share a global directory, with different processes referring to different database files, depending on environment variable values. For example, in the global directory created by :code:`source /usr/local/etc/ydb_env_set`, environment variables are used to allow a single global directory to be used for multiple environments, depending on the value of :code:`$ydb_dir`.

.. parsed-literal::

   ydbuser@ydbdev:~$ **ydb_gbldir=.yottadb/r2.06_x86_64/g/yottadb.gld yottadb -run GDE show -segment**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/.yottadb/r2.06_x86_64/g/yottadb.gld
   %GDE-I-VERIFY, Verification OK



				   *** SEGMENTS ***
    Segment                         File (def ext: .dat)Acc Typ Block      Alloc Exten     Options
    ----------------------------------------------------------------------------------------------
    DEFAULT                         $ydb_dir/$ydb_rel/g/yottadb.dat
							BG  DYN  4096      10000 20000     GLOB=10000
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    YDBAIM                          $ydb_dir/$ydb_rel/g/%ydbaim.dat
							BG  DYN  2048      10000 20000     GLOB=2000
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    YDBJNLF                         $ydb_dir/$ydb_rel/g/%ydbjnlf.dat
							MM  DYN  4096      10000 20000     DEFER
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   FBWR=   0
    YDBOCTO                         $ydb_dir/$ydb_rel/g/%ydbocto.dat
							BG  DYN  2048      10000 20000     GLOB=2000
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
   %GDE-I-NOACTION, Not updating Global Directory /home/ydbuser/.yottadb/r2.06_x86_64/g/yottadb.gld
   ydbuser@ydbdev:~$

.. note::

    The parameters in the global directory are used only by `MUPIP CREATE <../AdminOpsGuide/dbmgmt.html#create>`_ to create a new database file. At other times, the global directory is used only to map global variable names to database files. So, if you change the global directory, existing database files are not changed. If you change a parameter in a database file, unless you also change the global directory used to create the database file, the next time you create that file, it will use old parameters in the global directory.

The :code:`show -map` command gives a visualization of the mapping of names to database files in the global directory.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run GDE show -map**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   %GDE-I-VERIFY, Verification OK



				     *** MAP ***
      -  -  -  -  -  -  -  -  -  - Names -  -  - -  -  -  -  -  -  -
    From                            Up to                            Region / Segment / File(def ext: .dat)
    --------------------------------------------------------------------------------------------------------------------------
    %                               ...                              REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    LOCAL LOCKS                                                      REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
   %GDE-I-NOACTION, Not updating Global Directory /home/ydbuser/jnlex/yottadb.gld
   ydbuser@ydbdev:~$

Of course, this global directory is not very interesting as all global variables map to a single region. There are many reasons why one might want a multi-region database, including but not limited to:

- Database size: A single database file is limited to 16G blocks, which with the common block size of 4Ki [#]_ bytes, translates to a database of 64TB, not including the file header. A database consists of one or more database files, and while there is a theoretical YottaDB limit on the number of database files, it is so large that the only practical limit is the size of the underlying storage. (The maximum size of a database file is determined by the YottaDB release used to create it. A database file with a 4KiB block size created by an r1.x release of YottaDB has a limit of around 4TB even when used by an r2.x release of YottaDB.)
- Access control: As YottaDB uses the standard user-group-world model of access control (which may be further refined by Mandatory Access Controls; see `YottaDB Security Philosophy <../AdminOpsGuide/securityph.html>`_), database file ownership and permissions can be used for access control (see :ref:`security` below). For example, mammalogists might have read-write access to database files that store information about mammals, while carcinologists have read-only access, with the reverse for database files that store information about crustaceans.
- Performance: Since the granularity of critical sections for committing updates is the database region, database "hot spots" can be reduced by configuring databases to map different global variables to different database files. Note, however, that when using transaction processing, it would improve performance to map related globals to the same region, as concurrent critical sections are needed for all global variables updated in a transaction.
- Manageability: Related information can be placed in a single database file. For example, Internet of Things (IoT) application stacks often include a cloud service that complements edge devices. Such a cloud service might be configured to map the data for each edge device in a separate database file.

.. [#]  YottaDB uses prefixes like Ki & Mi for binary prefixes, and K and M for decimal & prefixes whose bases are not specified.

Let's make the single-region database a little more interesting.

+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
Exercise - Separate Regions for Mammalogists and Carcinologists
+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

Continue using the database in the :code:`jnlex` directory created for the journaling exercise.

While not essential, it may be conceptually helpful to build the global directory from the bottom up - first create the Segments, then the Regions, and then the Namespaces.

.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -run GDE**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   %GDE-I-VERIFY, Verification OK


   GDE> **add -segment MAMMALS -file_name=$HOME/jnlex/linnaeus.dat**
   GDE> **add -segment CRUSTACEANS -file_name=$HOME/jnlex/brunnich.dat**
   GDE> **show -segment**

				   *** SEGMENTS ***
    Segment                         File (def ext: .dat)Acc Typ Block      Alloc Exten     Options
    ----------------------------------------------------------------------------------------------
    CRUSTACEANS                     $HOME/jnlex/brunnich.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    DEFAULT                         $HOME/jnlex/yottadb.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    MAMMALS                         $HOME/jnlex/linnaeus.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
   GDE>

Then we can map the Regions to the Segments. The Segment names are specified with the :code:`-dynamic` qualifier.

.. parsed-literal::

   GDE> **add -region MAMMALS -dynamic=MAMMALS**
   GDE> **add -region CRUSTACEANS -dynamic=CRUSTACEANS**
   GDE> **show -region**

				   *** REGIONS ***
												  Std      Inst
				    Dynamic                          Def      Rec   Key Null      Null     Freeze Qdb   Epoch              LOCK
    Region                          Segment                         Coll     Size  Size Subs      Coll Jnl on Err Rndwn Taper AutoDB Stats Crit
    -------------------------------------------------------------------------------------------------------------------------------------------
    CRUSTACEANS                     CRUSTACEANS                        0      256    64 NEVER     Y    N   N      N     Y     N      Y     Sep
    DEFAULT                         DEFAULT                            0      256    64 NEVER     Y    N   N      N     Y     N      Y     Sep
    MAMMALS                         MAMMALS                            0      256    64 NEVER     Y    N   N      N     Y     N      Y     Sep
   GDE>

Now map the Namespaces to the Regions.

.. parsed-literal::

   GDE> **add -name Horse -region=MAMMALS**
   GDE> **add -name Platypus -region=MAMMALS**
   GDE> **add -name Crab -region=CRUSTACEANS**
   GDE> **add -name Lobster -region=CRUSTACEANS**
   GDE> **show -name**

	    *** NAMES ***
    Global                             Region
    ------------------------------------------------------------------------------
    *                                  DEFAULT
    Crab                               CRUSTACEANS
    Horse                              MAMMALS
    Lobster                            CRUSTACEANS
    Platypus                           MAMMALS
   GDE>

You can examine the entire map, and ask GDE to perform a check for consistency.

.. parsed-literal::

   GDE> **show -map**

				     *** MAP ***
      -  -  -  -  -  -  -  -  -  - Names -  -  - -  -  -  -  -  -  -
    From                            Up to                            Region / Segment / File(def ext: .dat)
    --------------------------------------------------------------------------------------------------------------------------
    %                               Crab                             REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    Crab                            Crab0                            REG = CRUSTACEANS
								     SEG = CRUSTACEANS
								     FILE = $HOME/jnlex/brunnich.dat
    Crab0                           Horse                            REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    Horse                           Horse0                           REG = MAMMALS
								     SEG = MAMMALS
								     FILE = $HOME/jnlex/linnaeus.dat
    Horse0                          Lobster                          REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    Lobster                         Lobster0                         REG = CRUSTACEANS
								     SEG = CRUSTACEANS
								     FILE = $HOME/jnlex/brunnich.dat
    Lobster0                        Platypus                         REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    Platypus                        Platypus0                        REG = MAMMALS
								     SEG = MAMMALS
								     FILE = $HOME/jnlex/linnaeus.dat
    Platypus0                       ...                              REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
    LOCAL LOCKS                                                      REG = DEFAULT
								     SEG = DEFAULT
								     FILE = $HOME/jnlex/yottadb.dat
   GDE> **verify**
   %GDE-I-VERIFY, Verification OK


   GDE>

To interpret the above, the first column is the first global variable residing in a Region, and the second is the next global variable not in the Region, i.e., the Region is all global variables starting with the first, and up to, but not including the second.

- The entry with :code:`%` in the first column and :code:`Crab` in the second means all global variables starting with and including :code:`^%` (the first global variable name) up to, but not including :code:`^Crab` are mapped to Region and Segment :code:`DEFAULT` and the file :code:`$HOME/jnlex/yottadb.dat`.
- Since :code:`^Crab0` is the next global variable name after :code:`^Crab`, the next entry states that the global variable :code:`^Crab` is mapped to Region and Segment :code:`CRUSTACEANS` and the file :code:`$HOME/jnlex/brunnich.dat`.

Exiting GDE creates the global directory. You can then use a MUPIP CREATE command to create the database files. Notice that journal files must be separately created.

.. parsed-literal::

   GDE> **exit**
   %GDE-I-VERIFY, Verification OK

   %GDE-I-GDUPDATE, Updating Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   ydbuser@ydbdev:~$

Now create database files using MUPIP CREATE (notice that it creates two new database files, and tells you that one file already exists).

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip create**
   %YDB-I-DBFILECREATED, Database file /home/ydbuser/jnlex/brunnich.dat created
   %YDB-E-DBOPNERR, Error opening database file /home/ydbuser/jnlex/yottadb.dat
   %SYSTEM-E-ENO17, File exists
   %YDB-I-DBFILECREATED, Database file /home/ydbuser/jnlex/linnaeus.dat created
   %YDB-F-DBNOCRE, Not all specified database files, or their associated journal files were created
   ydbuser@ydbdev:~$

Turn on journaling for the newly created database files. This is not done automatically by MUPIP CREATE because typically after a new database file is created, initial data is loaded into it, and there is no need to journal or recover that initial data load. In this case, since there is no initial data load for this exercise, we turn on journaling immediately after creating the database files.

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip set -journal=enable,on,before -region CRUSTACEANS,MAMMALS**
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/brunnich.mjl created for region CRUSTACEANS with BEFORE_IMAGES
   %YDB-I-JNLSTATE, Journaling state for region CRUSTACEANS is now ON
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/linnaeus.mjl created for region MAMMALS with BEFORE_IMAGES
   %YDB-I-JNLSTATE, Journaling state for region MAMMALS is now ON
   ydbuser@ydbdev:~$

For production environments, we suggest that you put your GDE commands in a text file and invoke them with a heredoc or using GDE's @ command. Put the text file under version control.

+++++++++++++++++++++++++++++++++++++++++++++
Exercise - Recovering a Multi-region Database
+++++++++++++++++++++++++++++++++++++++++++++

Recovering a multi-region database after a crash is no different from recovering a single-region database.


.. parsed-literal::

   ydbuser@ydbdev:~$ **yottadb -direct**

   YDB>\ **set ^X=$zdate($horolog,"MON DD, YEAR") ; open the first database region, DEFAULT**

   YDB>\ **set ^Horse(^X)="Shetland" ; open a second database region, MAMMALS**

   YDB>\ **set ^Crab(^X)="Horseshoe" ; open last database region, CRUSTACEANS**

   YDB>\ **zwrite ^Crab,^Horse,^X ; show data in database**
   ^Crab("JUL 10, 2026")="Horseshoe"
   ^Horse("JUL 10, 2026")="Shetland"
   ^X="JUL 10, 2026"

   YDB>

Now crash and reboot the virtual machine. Log in and again note the inability to open any database region.

.. parsed-literal::

   ydbuser@ydbdev:~$ **source jnlex/jnlex_env**
   ydbuser@ydbdev:~$ **yottadb -direct**

   YDB>\ **zwrite ^Crab**
   %YDB-E-REQRECOV, Error accessing database /home/ydbuser/jnlex/brunnich.dat.  Must be recovered on cluster node ydbdev.
   %YDB-I-TEXT, Error with database control shmctl
   %SYSTEM-E-ENO22, Invalid argument

   YDB>\ **zwrite ^Horse**
   %YDB-E-REQRECOV, Error accessing database /home/ydbuser/jnlex/linnaeus.dat.  Must be recovered on cluster node ydbdev.
   %YDB-I-TEXT, Error with database control shmctl
   %SYSTEM-E-ENO22, Invalid argument

   YDB>\ **zwrite ^X**
   %YDB-E-REQRECOV, Error accessing database /home/ydbuser/jnlex/yottadb.dat.  Must be recovered on cluster node ydbdev.
   %YDB-I-TEXT, Error with database control shmctl
   %SYSTEM-E-ENO22, Invalid argument

   YDB>\ **halt**
   ydbuser@ydbdev:~$

Recover the database using exactly the same command as before, and note that it recovers three regions, and you are now able to access all three regions of the database.

.. parsed-literal::

   ydbuser@ydbdev:~$ **mupip journal -recover -backward '\*'**
   %YDB-I-MUJNLSTAT, Initial processing started at Fri Jul 10 13:20:01 2026
   %YDB-I-MUJNLSTAT, Backward processing started at Fri Jul 10 13:20:01 2026
   %YDB-I-MUJNLSTAT, Before image applying started at Fri Jul 10 13:20:01 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026191132001
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026191132001
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026191132001
   %YDB-I-MUJNLSTAT, Forward processing started at Fri Jul 10 13:20:01 2026
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Recover successful
   %YDB-I-MUJNLSTAT, End processing at Fri Jul 10 13:20:02 2026
   ydbuser@ydbdev:~$ **yottadb -direct**

   YDB>\ **zwrite ^Crab**
   ^Crab("JUL 10, 2026")="Horseshoe"

   YDB>\ **zwrite ^Horse**
   ^Horse("JUL 10, 2026")="Shetland"

   YDB>\ **zwrite ^X**
   ^X="JUL 10, 2026"

   YDB>\ **halt**
   ydbuser@ydbdev:~$

--------------------------
No Daemon to Start or Stop
--------------------------

YottaDB has no special startup or shutdown. The first process to open a database file sets up all the shared memory segments and control structures needed for database operation. The last one out cleans up and releases the shared memory. There is no daemon that needs to run with elevated privileges or which can be a single point of failure, a performance bottleneck or a potential security vulnerability.

Upon bringing the system back up from a crash or unclean shutdown (shutdown with open database files):

* For database regions that are not journaled, delete the database files and create new files.
* Database regions that are journaled using before image journaling (the type in the exercises above) are recovered using the MUPIP JOURNAL RECOVER BACKWARD command. See `Backward Recovery <../AdminOpsGuide/ydbjournal.html#backward-recovery>`_ for an explanation of how it works.
* Database regions that are journaled using nobefore image journaling are recovered by restoring a backup and using the MUPIP JOURNAL RECOVER FORWARD command. See `Forward Recovery <../AdminOpsGuide/ydbjournal.html#forward-recovery>`_ for an explanation of how it works.
* Database regions that constitute replicated instances (see :ref:`db-repl`) are recovered using `MUPIP JOURNAL ROLLBACK <../AdminOpsGuide/ydbjournal.html#rollback-on-line-noo-nline>`_ rather than `MUPIP JOURNAL RECOVER <../AdminOpsGuide/ydbjournal.html#recover>`_.

In all cases using journaling, the recovery point after a crash is the same - the last update or transaction in the journal files.

--------------------------
Environment Variables
--------------------------

The operation of YottaDB is controlled by a number of environment variables, described in the `YottaDB Administration and Operations Guide <../AdminOpsGuide/basicops.html#env-vars>`_.

- The most important one is `ydb_gbldir <../AdminOpsGuide/basicops.html#ydb-gbldir>`_, discussed above, which allows a process to access a global directory, which in turn allows it to access the database (global variables).

- The `ydb_dist <../AdminOpsGuide/basicops.html#ydb-dist>`_ environment variable points to the location where YottaDB is installed. If not set, the :code:`yottadb` and :code:`ydbsh` executables will set it so that M code in the process, and child processes, locates the directory where YottaDB is installed. If you are using languages other than M, it should be explicitly set so that application code can find the YottaDB installation it should use.

- M code requires `$ZROUTINES <../ProgrammersGuide/isv.html#zroutines>`_ with which to locate routines to execute. $ZROUTINES is initialized from `ydb_routines <../AdminOpsGuide/basicops.html#ydb-routines>`_ at process startup. If $ydb_routines has no value, YottaDB initializes $ZROUTINES to the routines which are part of the YottaDB installation.

- An important environment variable for M code is `ydb_chset <../AdminOpsGuide/basicops.html#ydb-chset>`_, which determines whether strings should be treated as each character being one byte in length or whether a character can be encoded in UTF-8, with a variable length in bytes.

- If the environment is initialized and managed by sourcing `ydb_env_set <../AdminOpsGuide/basicops.html#ydb-env-set>`_, it sets the above environment variables as well as other useful environment variables, such as `ydb_readline <../AdminOpsGuide/basicops.html#ydb-readline>`_, which enables the use of `GNU Readline <https://www.gnu.org/software/readline/>`_ to edit interactive commands, and recall commands across sessions. It also sets reasonable values for other environment variables. :code:`ydb_env_set` manages an environment in a directory specified by $ydb_dir, which defaults to :code:`$HOME/.yottadb`.

YottaDB environment variables are documented in the `Environment Variables <../AdminOpsGuide/basicops.html#environment-variables>`_ section of the Administration and Operations Guide. You saw the environment variables when unsetting them in `Exercise 2 - Recovery from Scratch <#exercise-2-recovery-from-scratch>`_.

.. _security:

--------
Security
--------

YottaDB was designed from the very beginning to be secure.

.. note::

   Absolute security does not exist in this universe. For a discussion that bridges philosophy and technology, Bruce Schneier's `Secrets and Lies <http://www.schneier.com/book-sandl.html>`_ is dated but still relevant and readable.

A YottaDB process can access a database file only if the file ownership and permissions allow it to do so. As complexity is the enemy of security, the YottaDB security model is simple, easy to understand, and documented. See also the `YottaDB Security Philosophy <../AdminOpsGuide/securityph.html>`_.

+++++++++++++++++++++++++++++++++++++++++++++++++++++++++
Exercise - Access Controls with Ownership and Permissions
+++++++++++++++++++++++++++++++++++++++++++++++++++++++++

In the following, Linux file permissions are used to allow the owner to read and write all database files, other users in the same group to have read-only access to a database file, and no access whatsoever to another database file. Since this exercise will involve a different, newly created user, and since the global directory in :code:`jnlex` uses the environment variable $HOME, the global directory must be edited to replace :code:`$HOME` with :code:`/home/ydbuser`.


.. parsed-literal::

   ydbuser@ydbdev:~$ **source jnlex/jnlex_env**
   ydbuser@ydbdev:~$ **yottadb -run GDE**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   %GDE-I-VERIFY, Verification OK


   GDE> **change -segment DEFAULT -file=/home/ydbuser/jnlex/yottadb.dat**
   GDE> **change -segment CRUSTACEANS -file=/home/ydbuser/jnlex/brunnich.dat**
   GDE> **change -segment MAMMALS -file=/home/ydbuser/jnlex/linnaeus.dat**
   GDE> **show -segment**

				   *** SEGMENTS ***
    Segment                         File (def ext: .dat)Acc Typ Block      Alloc Exten     Options
    ----------------------------------------------------------------------------------------------
    CRUSTACEANS                     /home/ydbuser/jnlex/brunnich.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    DEFAULT                         /home/ydbuser/jnlex/yottadb.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
    MAMMALS                         /home/ydbuser/jnlex/linnaeus.dat
							BG  DYN  4096        100   100     GLOB=1024
											   LOCK= 220
											   RES =   0
											   ENCR= OFF
											   MSLT=1024
											   DALL= YES
											   AIO = OFF
											   FBWR=   0
   GDE> **exit**
   %GDE-I-VERIFY, Verification OK

   %GDE-I-GDUPDATE, Updating Global Directory file
	   /home/ydbuser/jnlex/yottadb.gld
   ydbuser@ydbdev:~$

Change the permissions as shown, and make updates to confirm that user :code:`ydbuser` can update all three regions.

.. parsed-literal::

   ydbuser@ydbdev:~$ **ls -l jnlex/\*.dat**
   -rw-rw-rw- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/brunnich.dat
   -rw-rw-rw- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/linnaeus.dat
   -rw-rw-rw- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/yottadb.dat
   ydbuser@ydbdev:~$ **chmod go-rw jnlex/brunnich.dat ; chmod go-w jnlex/linnaeus.dat**
   ydbuser@ydbdev:~$ **ls -l jnlex/\*.dat**
   -rw------- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/brunnich.dat
   -rw-r--r-- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/linnaeus.dat
   -rw-rw-rw- 1 ydbuser ydbuser 4612096 Jul 10 13:20 jnlex/yottadb.dat
   ydbuser@ydbdev:~$ **yottadb -direct**

   YDB>\ **set ^X=$zdate($horolog,"MON DD, YEAR"),^Horse(^X)="Clydesdale",^Crab(^X)="Coconut"**

   YDB>\ **zwrite ^Crab,^Horse,^X**
   ^Crab("JUL 10, 2026")="Coconut"
   ^Horse("JUL 10, 2026")="Clydesdale"
   ^X="JUL 10, 2026"

   YDB>\ **halt**
   ydbuser@ydbdev:~$

Create another user who is also a member of the :code:`ydbuser` group, and note that a process of that user can update :code:`yottadb.dat` (the database file for the DEFAULT region), can read but not update :code:`linnaeus.dat` (the database file for the MAMMALS region), and cannot even read :code:`brunnich.dat` (the database file for the CRUSTACEANS region).

.. parsed-literal::

   ydbuser@ydbdev:~$ **sudo useradd -g ydbuser -s /bin/bash -m staffuser**
   \[sudo\] password for ydbuser:
   ydbuser@ydbdev:~$ **sudo -E su staffuser**
   staffuser@ydbdev:/home/ydbuser$ **$ydb_dist/yottadb -direct # must specify $ydb_dist because alias for yottadb is not inherited**

   YDB>\ **zwrite ^X ; reading yottadb.dat works**
   ^X="JUL 10, 2026"

   YDB>\ **zwrite ^Horse ; reading linnaeus.dat works**
   ^Horse("JUL 10, 2026")="Clydesdale"

   YDB>\ **zwrite ^Crab ; reading brunnich.dat fails**
   %YDB-E-DBFILERR, Error with database file /home/ydbuser/jnlex/brunnich.dat
   %SYSTEM-E-ENO13, Permission denied

   YDB>\ **set ^Horse(^X)="Appaloosa" ; updating linnaeus.dat fails**
   %YDB-E-DBPRIVERR, No privilege for attempted update operation for file: /home/ydbuser/jnlex/linnaeus.dat

   YDB>\ **set ^X=$zdate($horolog-30,"MON DD, YEAR") zwrite ^X ; updating yottadb.dat works**
   ^X="JUN 10, 2026"

   YDB>\ **halt**
   staffuser@ydbdev:/home/ydbuser$ **exit**
   exit
   ydbuser@ydbdev:~$ **sudo userdel -r staffuser**
   userdel: staffuser mail spool (/var/mail/staffuser) not found
   ydbuser@ydbdev:~$

.. _db-repl:

----------------------
Database Replication
----------------------

When an application must have the best possible continuity of business, use database replication to create logical multi-site configurations. Unlike techniques like high-availability clustering that have a single point of failure (the cluster hardware and software), YottaDB replication uses "share nothing" logical multi-site instances with no single point of failure.

Furthermore, YottaDB database replication can be used to provide continuous application availability in the face of not just unplanned events, such as system crashes, but also planned events like application and system upgrades, and even most upgrades that involve application schema changes. Database replication has functionality beyond business continuity, as discussed in the `Database Replication chapter of the Administration and Operations Guide <../AdminOpsGuide/dbrepl.html>`_.

YottaDB replication is restricted to 20,000 kilometers between data centers (since the circumference of Planet Earth is approximately 40,000 kilometers, it is difficult to place data centers more than 20,000 kilometers apart). In our example, we will simulate data centers in Santiago (33°S, 70°W), Paris (49°N, 2°E) and Melbourne (37°S, 144°E). Santiago to Paris is 11,642 kilometers, Paris to Melbourne is 16,781 kilometers, and Melbourne to Santiago is 11,269 kilometers (approximately).

++++++++++++++++++++++
Exercise - Replication
++++++++++++++++++++++

Because replication builds on journaling, use the :code:`jnlex` directory created above. Enhance the :code:`jnlex/jnlex_env` shell script to assign values to two more environment variables, :code:`ydb_repl_instance` and :code:`ydb_repl_instname`. :code:`ydb_repl_instance` is the name of a file where a replicated instance stores information about the state of replication and :code:`ydb_repl_instname` is the name of an instance - in this case, :code:`dummy`, but we will change it as we create copies of the instances.

.. parsed-literal::

   **export ydb_dist=$(dirname $(realpath /usr/local/bin/ydb))**
   **export ydb_routines=". $ydb_dist/libyottadbutil.so"**
   **export ydb_dir=/home/ydbuser/jnlex**
   **export ydb_gbldir=$ydb_dir/yottadb.gld**
   **export ydb_chset=M**
   **export ydb_readline=1**
   **export ydb_repl_instance=$ydb_dir/yottadb.repl**
   **export ydb_repl_instname=dummy**
   **alias yottadb=$ydb_dist/yottadb**
   **alias mupip=$ydb_dist/mupip**

After sourcing :code:`jnlex/jnlex_env` to set the environment variables, turn on replication. This will create a new set of journal files without a link to the prior journal files, as the journal formats differ for replicated vs. unreplicated database regions. Since the prior generation journal files will not be used again, delete them after creating the new journal files.

Processes in replicated instances write updates to a shared memory segment called a Journal Pool, from which Source Server processes send them to replicating instances.

.. parsed-literal::

   ydbuser@ydbdev:~$ **source jnlex/jnlex_env**
   ydbuser@ydbdev:~$ **mupip set -replication=on -region DEFAULT,CRUSTACEANS,MAMMALS**
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026191165637
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/brunnich.mjl created for region CRUSTACEANS with BEFORE_IMAGES
   %YDB-I-PREVJNLLINKCUT, Previous journal file name link set to NULL in new journal file /home/ydbuser/jnlex/brunnich.mjl created for database file /home/ydbuser/jnlex/brunnich.dat
   %YDB-I-JNLSTATE, Journaling state for region CRUSTACEANS is now ON
   %YDB-I-REPLSTATE, Replication state for region CRUSTACEANS is now ON
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026191165637
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/yottadb.mjl created for region DEFAULT with BEFORE_IMAGES
   %YDB-I-PREVJNLLINKCUT, Previous journal file name link set to NULL in new journal file /home/ydbuser/jnlex/yottadb.mjl created for database file /home/ydbuser/jnlex/yottadb.dat
   %YDB-I-JNLSTATE, Journaling state for region DEFAULT is now ON
   %YDB-I-REPLSTATE, Replication state for region DEFAULT is now ON
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026191165637
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/linnaeus.mjl created for region MAMMALS with BEFORE_IMAGES
   %YDB-I-PREVJNLLINKCUT, Previous journal file name link set to NULL in new journal file /home/ydbuser/jnlex/linnaeus.mjl created for database file /home/ydbuser/jnlex/linnaeus.dat
   %YDB-I-JNLSTATE, Journaling state for region MAMMALS is now ON
   %YDB-I-REPLSTATE, Replication state for region MAMMALS is now ON
   ydbuser@ydbdev:~$ **rm jnlex/\*.mjl_\***
   ydbuser@ydbdev:~$

Create some shell scripts to avoid retyping commands, and make them executable. Then shut down the Acculturation Guide virtual machine cleanly.

.. parsed-literal::

   ydbuser@ydbdev:~$ **cat jnlex/originating_stop**
   **#!/bin/sh**
   **$ydb_dist/mupip replicate -source -shutdown -timeout=0**
   **$ydb_dist/mupip rundown -region "\*"**
   ydbuser@ydbdev:~$ **cat jnlex/replicating_start**
   **#!/bin/sh**
   **$ydb_dist/mupip replicate -source -start -passive -instsecondary=dummy -buffsize=1048576 -log=$ydb_dir/source_dummy.log**
   **$ydb_dist/mupip replicate -receive -start -listenport=4000 -buffsize=1048576 -log=$ydb_dir/receive_`date +%Y%m%d:%H:%M:%S`.log**
   ydbuser@ydbdev:~$ **cat jnlex/replicating_stop**
   **#!/bin/sh**
   **$ydb_dist/mupip replicate -receive -shutdown -timeout=0**
   **$ydb_dist/mupip replicate -source -shutdown -timeout=0**
   **$ydb_dist/mupip rundown -region "\*"**
   ydbuser@ydbdev:~$ **chmod +x jnlex/originating_stop jnlex/replicating_st\***
   ydbuser@ydbdev:~$ **sudo shutdown --poweroff now**
   \[sudo\] password for ydbuser:
   ydbuser@ydbdev:~$ Connection to localhost closed by remote host.
   Connection to localhost closed.
   $

Make three copies of the Acculturation Guide disk image called :code:`Paris.vmdk`, :code:`Melbourne.vmdk` and :code:`Santiago.vmdk`. Alternatively, if your host system is short of disk space, make two copies and rename the original :code:`Debian-13_yottadbworkshop.vmdk` file to that of the third location.

If you are using qcow2 or vmdk disk images with QEMU on Linux, you can use a feature that allows a disk image to be created off a base image so that the base image does not change and all changes go to the new disk image. Check with your virtualization software to determine whether it supports this feature. Execute commands such as the following on the host (with the guest shut down) - depending on the version of QEMU on your computer, the exact command may vary.

.. parsed-literal::

   $ **qemu-img create -f vmdk -F vmdk -o zeroed_grain,backing_file=Debian-13_yottadbworkshop.vmdk Paris.vmdk**
   Formatting 'Paris.vmdk', fmt=vmdk size=107374182400 backing_file=Debian-13_yottadbworkshop.vmdk backing_fmt=vmdk compat6=off hwversion=undefined zeroed_grain=on
   $ **qemu-img create -f vmdk -F vmdk -o zeroed_grain,backing_file=Debian-13_yottadbworkshop.vmdk Melbourne.vmdk**
   Formatting 'Melbourne.vmdk', fmt=vmdk size=107374182400 backing_file=Debian-13_yottadbworkshop.vmdk backing_fmt=vmdk compat6=off hwversion=undefined zeroed_grain=on
   $ **qemu-img create -f vmdk -F vmdk -o zeroed_grain,backing_file=Debian-13_yottadbworkshop.vmdk Santiago.vmdk**
   Formatting 'Santiago.vmdk', fmt=vmdk size=107374182400 backing_file=Debian-13_yottadbworkshop.vmdk backing_fmt=vmdk compat6=off hwversion=undefined zeroed_grain=on
   $ **ls -l \*.vmdk**
   -rw-r--r-- 1 ydbuser ydb 12512526336 Jul 10 17:36 Debian-13_yottadbworkshop.vmdk
   -rw-r--r-- 1 ydbuser ydb    13172736 Jul 13 11:50 Melbourne.vmdk
   -rw-r--r-- 1 ydbuser ydb    13172736 Jul 13 11:49 Paris.vmdk
   -rw-r--r-- 1 ydbuser ydb    13172736 Jul 13 11:50 Santiago.vmdk
   $

Now boot the three virtual machines. Each virtual machine will need two ports to be forwarded from the host, one for ssh access forwarded to port 22 on each virtual machine and one for replication forwarded to port 4000 on each virtual machine (i.e., a total of six ports on the host for the three instances). The examples here use host ports:

- 2221 & 3000 for Santiago,
- 2222 & 5000 for Paris, and
- 2223 & 6000 for Melbourne.

The commands given here use QEMU on Linux - use the commands appropriate to virtualization on your host.

.. parsed-literal::

   **qemu-system-x86_64 -enable-kvm -cpu host -m 512 -net nic -net user,hostfwd=tcp::2221-:22,hostfwd=tcp::3000-:4000 -hda Santiago.vmdk &**
   **qemu-system-x86_64 -enable-kvm -cpu host -m 512 -net nic -net user,hostfwd=tcp::2222-:22,hostfwd=tcp::5000-:4000 -hda Paris.vmdk &**
   **qemu-system-x86_64 -enable-kvm -cpu host -m 512 -net nic -net user,hostfwd=tcp::2223-:22,hostfwd=tcp::6000-:4000 -hda Melbourne.vmdk &**

Since you will be interacting with multiple virtual machines, there is the possibility of confusion. I recommend using separate tabs or windows on your terminal emulator to connect to each machine.

Change the name of each virtual machine from :code:`ydbdev` to its location. The examples here are from the Santiago machine. You should do likewise with Paris and Melbourne. To effect a name change, you will need to (as root, using :code:`sudo`) edit the files :code:`/etc/hosts` and :code:`/etc/hostname` to change :code:`ydbdev` to :code:`santiago` and then reboot. Use the appropriate command on your terminal emulator to change the tab or window name to that of the machine you will access from that tab or window.

.. parsed-literal::

   ydbuser@santiago:~$ **cat /etc/hostname**
   santiago
   ydbuser@santiago:~$ **cat /etc/hosts**
   127.0.0.1       localhost
   127.0.1.1       santiago.yottadb.com    santiago

   # The following lines are desirable for IPv6 capable hosts
   ::1     localhost ip6-localhost ip6-loopback
   ff02::1 ip6-allnodes
   ff02::2 ip6-allrouters
   ydbuser@santiago:~$

To make it more realistic (and to reduce the probability of operator error), on each machine, execute :code:`sudo dpkg-reconfigure tzdata` to specify the "local" time zone.

.. parsed-literal::

   ydbuser@santiago:~$ **date**
   Mon Jul 13 13:31:21 -04 2026
   ydbuser@santiago:~$

   ydbuser@paris:~$ **date**
   Mon Jul 13 19:32:08 CEST 2026
   ydbuser@paris:~$

   ydbuser@melbourne:~$ **date**
   Tue Jul 14 03:32:40 AEST 2026
   ydbuser@melbourne:~$

On each machine, edit :code:`jnlex/jnlex_env` in each instance and change the line :code:`export ydb_repl_instname=dummy` to the name of that instance. For example, on the Santiago instance:

.. parsed-literal::

   **export ydb_dist=$(dirname $(realpath /usr/local/bin/ydb))**
   **export ydb_routines=". $ydb_dist/libyottadbutil.so"**
   **export ydb_dir=/home/ydbuser/jnlex**
   **export ydb_gbldir=$ydb_dir/yottadb.gld**
   **export ydb_chset=M**
   **export ydb_readline=1**
   **export ydb_repl_instance=$ydb_dir/yottadb.repl**
   **export ydb_repl_instname=santiago**
   **alias yottadb=$ydb_dist/yottadb**
   **alias mupip=$ydb_dist/mupip**

Then on each instance, create a replication instance file. From Santiago, for example:

.. parsed-literal::

   ydbuser@santiago:~$ **source jnlex/jnlex_env**
   ydbuser@santiago:~$ **mupip replicate -instance_create**
   ydbuser@santiago:~$ **ls -l jnlex/\*.repl**
   -rw-rw-r-- 1 ydbuser ydbuser 2048 Jul 13 14:04 jnlex/yottadb.repl
   ydbuser@santiago:~$

Start the configuration with Paris as the originating primary instance, and Santiago and Melbourne in replicating secondary roles. The following commands, on the three instances, can be executed in any order.

Start Santiago as a replicating instance.

.. parsed-literal::

   ydbuser@santiago:~$ **jnlex/replicating_start**
   Mon Jul 13 14:15:39 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@santiago:~$

Start Melbourne as a replicating instance.

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_start**
   Tue Jul 14 04:15:54 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@melbourne:~$

Start Paris as an originating instance replicating to Santiago and Melbourne (notice the use of ports on the host to reach the different replicating instances in the virtual machines).

.. parsed-literal::

   ydbuser@paris:~$ **mupip replicate -source -start -instsecondary=santiago -secondary=10.0.2.2:3000 -buffsize=1048576 -log=/home/ydbuser/jnlex/santiago_`date +%Y%m%d:%H:%M:%S`.log**
   Mon Jul 13 20:17:55 2026 : Initiating START of source server for secondary instance [santiago]
   ydbuser@paris:~$ **mupip replicate -source -start -instsecondary=melbourne -secondary=10.0.2.2:6000 -buffsize=1048576 -log=/home/ydbuser/jnlex/melbourne_`date +%Y%m%d:%H:%M:%S`.log**
   Mon Jul 13 20:18:05 2026 : Initiating START of source server for secondary instance [melbourne]
   ydbuser@paris:~$

Start a YottaDB process in Paris and perform some database updates:

.. parsed-literal::

   ydbuser@paris:~$ **yottadb -direct**

   YDB>\ **set ^Weather("Paris",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Rainy"**

   YDB>

Verify that the data is replicated at Santiago and Melbourne. Execute the following at both instances:

.. parsed-literal::

   ydbuser@melbourne:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Paris",67764,73143)="Rainy"

   YDB>\ **halt**
   ydbuser@melbourne:~$

Bring down Melbourne (simulating system maintenance, or a network outage), but leave Santiago untouched.

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_stop**
   Tue Jul 14 05:16:06 2026 : Forcing immediate shutdown
   Tue Jul 14 05:16:06 2026 : Initiating shut down
   Tue Jul 14 05:16:07 2026 : Receive pool shared memory removed
   Tue Jul 14 05:16:07 2026 : Receive pool semaphore removed
   Tue Jul 14 05:16:07 2026 : Forcing immediate shutdown
   Tue Jul 14 05:16:07 2026 : Initiating SHUTDOWN operation on source server pid [1053] for secondary instance [dummy]
   Tue Jul 14 05:16:07 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Tue Jul 14 05:16:08 2026 : Journal pool shared memory removed
   Tue Jul 14 05:16:08 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@melbourne:~$

Create another update in Paris.

.. parsed-literal::

   YDB>\ **set ^Weather("Paris",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Sunny"**

Verify that this is updated in Santiago.

.. parsed-literal::

   ydbuser@santiago:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"

   YDB>

But it is not replicated in Melbourne.

.. parsed-literal::

   ydbuser@melbourne:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Paris",67764,73143)="Rainy"

   YDB>

Restart Melbourne as a replicating instance and notice that it catches up with the update at the originating instance that was made when Melbourne was down.

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_start**
   Tue Jul 14 05:18:49 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@melbourne:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"

   YDB>

Now, simulate an unplanned outage of Paris by clicking on the "X" of the virtual machine console window, using :code:`kill -9` on the process on the host (e.g., :code:`pkill -9 -f 'qemu.*Paris.vmdk'`), or otherwise powering down the virtual machine (i.e., not a clean shutdown). Make Melbourne the new originating instance and Santiago its replicating instance. When an instance in a primary role goes down, YottaDB does not automatically bring up another instance in a primary role. As YottaDB does not have visibility of network status, a YottaDB instance in a secondary role cannot distinguish between a crashed primary and a network blip or outage that disrupts communication between it and the primary instance. YottaDB instances must be told whether to come up in a primary role or a secondary role.

.. note::

   In a controlled switchover for a planned outage, bring down the originating primary first, to ensure that you do not inadvertently have two concurrently operating originating primary instances.

Bring down Melbourne as a replicating instance and bring it up as the originating instance. Notice that you can bring up the Source Server process to replicate to Paris - it will make the connection when Paris comes up.

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_stop**
   Tue Jul 14 05:27:11 2026 : Forcing immediate shutdown
   Tue Jul 14 05:27:11 2026 : Initiating shut down
   Tue Jul 14 05:27:12 2026 : Receive pool shared memory removed
   Tue Jul 14 05:27:12 2026 : Receive pool semaphore removed
   Tue Jul 14 05:27:12 2026 : Forcing immediate shutdown
   Tue Jul 14 05:27:12 2026 : Initiating SHUTDOWN operation on source server pid [1101] for secondary instance [dummy]
   Tue Jul 14 05:27:12 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Tue Jul 14 05:27:13 2026 : Journal pool shared memory removed
   Tue Jul 14 05:27:13 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@melbourne:~$ **mupip replicate -source -start -instsecondary=santiago -secondary=10.0.2.2:3000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_santiago_`date +%Y%m%d:%H:%M:%S`.log**
   Tue Jul 14 05:28:06 2026 : Initiating START of source server for secondary instance [santiago]
   ydbuser@melbourne:~$ **mupip replicate -source -start -instsecondary=paris -secondary=10.0.2.2:5000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_paris_`date +%Y%m%d:%H:%M:%S`.log**
   Tue Jul 14 05:28:20 2026 : Initiating START of source server for secondary instance [paris]
   ydbuser@melbourne:~$

The MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC operation is used to (re)synchronize a replicating secondary instance with an originating primary instance. Both Santiago and Paris should perform the operation before they become secondary instances to Melbourne. First, Santiago (since Paris has crashed and is down):

.. parsed-literal::

   ydbuser@santiago:~$ **jnlex/replicating_stop**
   Mon Jul 13 15:31:38 2026 : Forcing immediate shutdown
   Mon Jul 13 15:31:38 2026 : Initiating shut down
   Mon Jul 13 15:31:39 2026 : Receive pool shared memory removed
   Mon Jul 13 15:31:39 2026 : Receive pool semaphore removed
   Mon Jul 13 15:31:39 2026 : Forcing immediate shutdown
   Mon Jul 13 15:31:39 2026 : Initiating SHUTDOWN operation on source server pid [1094] for secondary instance [dummy]
   Mon Jul 13 15:31:39 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Mon Jul 13 15:31:40 2026 : Journal pool shared memory removed
   Mon Jul 13 15:31:40 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@santiago:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Mon Jul 13 15:34:33 2026
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Mon Jul 13 15:34:33 2026
   Mon Jul 13 15:34:33 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Mon Jul 13 15:34:33 2026 : Waiting for a connection...
   Mon Jul 13 15:34:34 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Mon Jul 13 15:34:34 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:34840
   Mon Jul 13 15:34:34 2026 : Sending REPL_FETCH_RESYNC message with seqno 3 [0x3]
   Mon Jul 13 15:34:34 2026 : Source and Receiver sides have same endianness
   Mon Jul 13 15:34:34 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_santiago_20260714:05:28:06.log; Source Server PID = 1116
   Mon Jul 13 15:34:34 2026 : Received REPL_NEED_INSTINFO message from primary instance [melbourne]
   Mon Jul 13 15:34:34 2026 : Sending REPL_INSTINFO message
   Mon Jul 13 15:34:34 2026 : Received REPL_NEED_HISTINFO message for Seqno 3 [0x3]
   Mon Jul 13 15:34:34 2026 : Sending REPL_HISTINFO message with seqno 2 [0x2]
   Mon Jul 13 15:34:34 2026 : History sent : Start Seqno = 2 [0x2] : Stream Seqno = 0 [0x0] : Root Primary = [paris] : Cycle = [3] : Creator pid = 973 : Created time = 1783968308 [0x6a553234] : History number = 1 : Prev History number = 0 : Stream # = 0 : History type = 1
   Mon Jul 13 15:34:34 2026 : Received REPL_RESYNC_SEQNO message
   Mon Jul 13 15:34:34 2026 : Received RESYNC SEQNO is 3 [0x3]
   %YDB-I-MUJNLSTAT, Backward processing started at Mon Jul 13 15:34:34 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 3 [0x0000000000000003]
   %YDB-I-MUJNLSTAT, Before image applying started at Mon Jul 13 15:34:34 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026194153434
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026194153434
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026194153434
   %YDB-I-MUJNLSTAT, Forward processing started at Mon Jul 13 15:34:34 2026
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 3 [0x0000000000000003]
   %YDB-I-FILENOTCREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260713153433.txt not created
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Mon Jul 13 15:34:34 2026
   ydbuser@santiago:~$

The purpose of the MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC operation is for Santiago to roll its database state back to a common state shared with Melbourne, so that when Santiago starts to operate in a secondary role to Melbourne in a primary role, and it catches up to Melbourne, the two instances are logically in the same state. Any transactions rolled off are called "lost" transactions (see :ref:`repl-bcklogs`). In this case, no lost (unreplicated) transaction file was created as no transactions (updates) had to be rolled off to synchronize the instances.

Having completed the operation, start Santiago as a secondary, make an update in Melbourne, and verify that it is replicated to Santiago.

Start Santiago as a secondary:

.. parsed-literal::

   ydbuser@santiago:~$ **jnlex/replicating_start**
   Mon Jul 13 15:38:20 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@santiago:~$

Make an update in Melbourne:

.. parsed-literal::

   ydbuser@melbourne:~$ **yottadb -direct**

   YDB>\ **set ^Weather("Melbourne",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Balmy"**

   YDB>

Verify that it is replicated to Santiago:

.. parsed-literal::

   ydbuser@santiago:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"

   YDB>

Now reboot Paris to simulate its recovery. When the system comes up (before performing any other database access), perform a rollback fetchresync.

.. parsed-literal::

   ydbuser@paris:~$ **source jnlex/jnlex_env**
   ydbuser@paris:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Mon Jul 13 21:47:49 2026
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Mon Jul 13 21:47:49 2026
   Mon Jul 13 21:47:49 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Mon Jul 13 21:47:49 2026 : Waiting for a connection...
   Mon Jul 13 21:47:50 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Mon Jul 13 21:47:50 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:58290
   Mon Jul 13 21:47:50 2026 : Sending REPL_FETCH_RESYNC message with seqno 2 [0x2]
   Mon Jul 13 21:47:50 2026 : Source and Receiver sides have same endianness
   Mon Jul 13 21:47:50 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_paris_20260714:05:28:20.log; Source Server PID = 1121
   Mon Jul 13 21:47:50 2026 : Received REPL_NEED_INSTINFO message from primary instance [melbourne]
   Mon Jul 13 21:47:50 2026 : Sending REPL_INSTINFO message
   Mon Jul 13 21:47:50 2026 : Received REPL_NEED_HISTINFO message for Seqno 2 [0x2]
   Mon Jul 13 21:47:50 2026 : Sending REPL_HISTINFO message with seqno 1 [0x1]
   Mon Jul 13 21:47:50 2026 : History sent : Start Seqno = 1 [0x1] : Stream Seqno = 0 [0x0] : Root Primary = [paris] : Cycle = [1] : Creator pid = 1113 : Created time = 1783966675 [0x6a552bd3] : History number = 0 : Prev History number = -1 : Stream # = 0 : History type = 1
   Mon Jul 13 21:47:50 2026 : Received REPL_RESYNC_SEQNO message
   Mon Jul 13 21:47:50 2026 : Received RESYNC SEQNO is 2 [0x2]
   %YDB-I-MUJNLSTAT, Backward processing started at Mon Jul 13 21:47:50 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 2 [0x0000000000000002]
   %YDB-I-MUJNLSTAT, Before image applying started at Mon Jul 13 21:47:50 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026194214750
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026194214750
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026194214750
   %YDB-I-MUJNLSTAT, Forward processing started at Mon Jul 13 21:47:50 2026
   %YDB-I-FILENOTCREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260713214749.txt not created
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 2 [0x0000000000000002]
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Mon Jul 13 21:47:50 2026

Start Paris as a secondary, and verify that it catches up with the update made in Melbourne when Paris was down.

.. parsed-literal::

   ydbuser@paris:~$ **jnlex/replicating_start**
   Mon Jul 13 21:50:11 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@paris:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"

   YDB>

Now, create a database update in Melbourne.

.. parsed-literal::

   YDB>\ **set ^Weather("Melbourne",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Stormy"**

And confirm that it is replicated to both Santiago and Paris.

.. parsed-literal::

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Melbourne",67765,21999)="Stormy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"

   YDB>

Shut down replication on all three instances cleanly. Run the :code:`originating_stop` script in Melbourne:

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/originating_stop**
   Tue Jul 14 06:08:45 2026 : Forcing immediate shutdown
   Tue Jul 14 06:08:45 2026 : Initiating SHUTDOWN operation on source server pid [1116] for secondary instance [santiago]
   Tue Jul 14 06:08:45 2026 : Initiating SHUTDOWN operation on source server pid [1121] for secondary instance [paris]
   Tue Jul 14 06:08:45 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Tue Jul 14 06:08:46 2026 : Journal pool shared memory removed
   Tue Jul 14 06:08:46 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@melbourne:~$

and the :code:`replicating_stop` script in Paris and Santiago (only Paris is shown here; Santiago will be identical except for the times).

.. parsed-literal::

   ydbuser@paris:~$ **jnlex/replicating_stop**
   Mon Jul 13 22:09:22 2026 : Forcing immediate shutdown
   Mon Jul 13 22:09:22 2026 : Initiating shut down
   Mon Jul 13 22:09:23 2026 : Receive pool shared memory removed
   Mon Jul 13 22:09:23 2026 : Receive pool semaphore removed
   Mon Jul 13 22:09:23 2026 : Forcing immediate shutdown
   Mon Jul 13 22:09:23 2026 : Initiating SHUTDOWN operation on source server pid [1014] for secondary instance [dummy]
   Mon Jul 13 22:09:23 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Mon Jul 13 22:09:24 2026 : Journal pool shared memory removed
   Mon Jul 13 22:09:24 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@paris:~$

To end the exercise, shut down all three virtual machines cleanly with :code:`sudo shutdown --poweroff now`.

.. _repl-bcklogs:

------------------------
Replication and Backlogs
------------------------

In an ideal world, an originating instance never goes down with a backlog. In the real world, it can go down with a backlog of updates that have not been replicated. When the network between a primary and a secondary goes down, there are two choices (formalized by the `CAP Theorem <https://en.wikipedia.org/wiki/CAP_theorem>`_):

- Synchronous replication: the primary stops doing work until the network is recovered. This means the application is unavailable, but there is no backlog of updates to be replicated if the primary goes down.
- Asynchronous replication: the primary continues to do work, and the secondary falls behind the primary until the network is recovered and it can catch up. This means the application continues to be available, but if the primary goes down, there is a backlog of updates not replicated to the secondary.

The goal of YottaDB database replication is to create applications that are continuously available. With database replication, "five nines" availability of a YottaDB application can be a reality in the face of both unplanned and most planned events.

In order to provide continuity of business, when an originating primary instance goes down, a former replicating secondary instance can be brought up as the new originating primary instance to keep the application available. When the former originating primary instance comes up, it is in a secondary role, and the updates that were part of the backlog must be handled. YottaDB provides the hooks needed to create applications that are continuously available, but the application must take advantage of these hooks. Consider the following two-instance example (the notation P: 100 means that the site is operating as the primary and has committed update number 100):

+------------------------------+----------------------------------------------------------------------------------------------------------+
| Santiago                     |        Melbourne                                                                                         |
+==============================+==========================================================================================================+
| P:100                        |        S:95 (backlog of 5 updates)                                                                       |
+------------------------------+----------------------------------------------------------------------------------------------------------+
| Crashes                      |        P:95 (becomes the originating instance, starts processing, and keeps the organization operational)|
+------------------------------+----------------------------------------------------------------------------------------------------------+
| Repaired and brought back up |        P:120 (processing has moved it ahead)                                                             |
+------------------------------+----------------------------------------------------------------------------------------------------------+

This situation needs to be remedied, because updates (transactions) 96-100 on Santiago are different from updates 96-100 on Melbourne. This has a YottaDB part and an application software part. The YottaDB part is to roll back the transactions on the former originating primary instance with the MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC command. These rolled-back updates ("unreplicated" or "lost" transactions) are placed in a file and must be transmitted to the new originating instance for reprocessing/reconciliation by application logic.

+---------------------------------------------------------------------------------+-------------------------------------------------------------------+
| Santiago                                                                        |      Melbourne                                                    |
+=================================================================================+===================================================================+
| S: 95 (database rolled back; updates 96-100 in unreplicated transaction file)   |      P:120                                                        |
+---------------------------------------------------------------------------------+-------------------------------------------------------------------+
| S: 120 (catches up with Melbourne once replication resumes)                     |      P: 120 (receives unreplicated transaction file)              |
+---------------------------------------------------------------------------------+-------------------------------------------------------------------+
| S: 125 (unreplicated transactions make it back after reprocessing)              |      P: 125 (processing unreplicated transactions moves it ahead) |
+---------------------------------------------------------------------------------+-------------------------------------------------------------------+

Adding Paris to the example above complicates it only slightly. There are two cases to consider when Santiago crashes:

- Paris is at transaction 95 or less. In this case, Paris simply becomes a replicating instance to Melbourne and there is no need for Paris to roll back any transactions.

- Paris is at transaction 96 or more. In this case, when Paris becomes a replicating instance to Melbourne, it performs a rollback to transaction 95 before starting replication. The transactions in the unreplicated transaction file of Paris do not need to be sent to Melbourne for reprocessing because they will be in the unreplicated transaction file from Santiago.

+++++++++++++++++++++++++++++++++++
Exercise - Replication and Backlogs
+++++++++++++++++++++++++++++++++++

This exercise simulates a replication with a backlog. Start with Santiago as the originating instance replicating to Paris and Melbourne as replicating instances. Since Santiago most recently was a secondary instance, you should start Melbourne and Paris with MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC commands.

Start Santiago as the originating instance:

.. parsed-literal::

   ydbuser@santiago:~$ **source jnlex/jnlex_env**
   ydbuser@santiago:~$ **mupip replicate -source -start -instsecondary=paris -secondary=10.0.2.2:5000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_paris_`date +%Y%m%d%H%M%S`.log**
   Wed Jul 15 14:18:38 2026 : Initiating START of source server for secondary instance [paris]
   ydbuser@santiago:~$ **mupip replicate -source -start -instsecondary=melbourne -secondary=10.0.2.2:6000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_melbourne_`date +%Y%m%d%H%M%S`.log**
   Wed Jul 15 14:19:18 2026 : Initiating START of source server for secondary instance [melbourne]
   ydbuser@santiago:~$

At Paris (and also in Melbourne) perform the FETCHRESYNC operation and then start replication. You can ask YottaDB to tell you the health of replication and also the replication backlog. The following shows the interaction in Paris; do the same in Melbourne.

.. parsed-literal::

   ydbuser@paris:~$ **source jnlex/jnlex_env**
   ydbuser@paris:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Wed Jul 15 20:20:21 2026
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Wed Jul 15 20:20:21 2026
   Wed Jul 15 20:20:21 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Wed Jul 15 20:20:21 2026 : Waiting for a connection...
   Wed Jul 15 20:20:21 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Wed Jul 15 20:20:21 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:55166
   Wed Jul 15 20:20:21 2026 : Sending REPL_FETCH_RESYNC message with seqno 5 [0x5]
   Wed Jul 15 20:20:21 2026 : Source and Receiver sides have same endianness
   Wed Jul 15 20:20:21 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_paris_20260715141838.log; Source Server PID = 1035
   Wed Jul 15 20:20:21 2026 : Received REPL_NEED_INSTINFO message from primary instance [santiago]
   Wed Jul 15 20:20:21 2026 : Sending REPL_INSTINFO message
   Wed Jul 15 20:20:21 2026 : Received REPL_NEED_HISTINFO message for Seqno 5 [0x5]
   Wed Jul 15 20:20:21 2026 : Sending REPL_HISTINFO message with seqno 3 [0x3]
   Wed Jul 15 20:20:21 2026 : History sent : Start Seqno = 3 [0x3] : Stream Seqno = 0 [0x0] : Root Primary = [melbourne] : Cycle = [1] : Creator pid = 1116 : Created time = 1783970886 [0x6a553c46] : History number = 2 : Prev History number = 1 : Stream # = 0 : History type = 1
   Wed Jul 15 20:20:21 2026 : Received REPL_RESYNC_SEQNO message
   Wed Jul 15 20:20:21 2026 : Received RESYNC SEQNO is 5 [0x5]
   %YDB-I-MUJNLSTAT, Backward processing started at Wed Jul 15 20:20:21 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 5 [0x0000000000000005]
   %YDB-I-MUJNLSTAT, Before image applying started at Wed Jul 15 20:20:21 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026196202021
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026196202021
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026196202021
   %YDB-I-MUJNLSTAT, Forward processing started at Wed Jul 15 20:20:22 2026
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 5 [0x0000000000000005]
   %YDB-I-FILENOTCREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260715202021.txt not created
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Wed Jul 15 20:20:22 2026
   ydbuser@paris:~$

After doing the same in Melbourne, bring Paris and Melbourne back up as secondary instances to Santiago.

.. parsed-literal::

   ydbuser@paris:~$ **jnlex/replicating_start**
   Wed Jul 15 20:23:22 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@paris:~$

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_start**
   Thu Jul 16 04:23:16 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@melbourne:~$

On Santiago, the primary, you can also check replication health and the backlog. Notice that if you do not specify which replication connection you want details for, you get information on all of them.

.. parsed-literal::

   ydbuser@santiago:~$ **mupip replicate -source -checkhealth**
   Wed Jul 15 14:25:13 2026 : Initiating CHECKHEALTH operation on source server pid [1035] for secondary instance name [paris]
   PID 1035 Source server is alive in ACTIVE mode
   Wed Jul 15 14:25:13 2026 : Initiating CHECKHEALTH operation on source server pid [1040] for secondary instance name [melbourne]
   PID 1040 Source server is alive in ACTIVE mode
   ydbuser@santiago:~$ **mupip replicate -source -showbacklog**
   Wed Jul 15 14:25:30 2026 : Initiating SHOWBACKLOG operation on source server pid [1035] for secondary instance [paris]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 4
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 4
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 4
   %YDB-I-SRCBACKLOGSTATUS, Instance paris is behind by 0 transaction(s)
   Wed Jul 15 14:25:30 2026 : Initiating SHOWBACKLOG operation on source server pid [1040] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 4
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 4
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 4
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne is behind by 0 transaction(s)
   ydbuser@santiago:~$

There is an important difference between the MUPIP REPLICATE SOURCE SHOWBACKLOG command executed on the instance in a primary role and the MUPIP REPLICATE RECEIVER SHOWBACKLOG executed on instances in secondary roles. The former is the difference between updates (transactions) committed to the primary instance database and those transmitted to a secondary instance or instances. The latter is the difference between updates received by an instance in a secondary role and those applied to its database.

.. note::

   The communication protocol between a primary and a secondary includes a "heartbeat". The secondary reports its committed sequence number to the primary on every heartbeat, which defaults to 15 seconds if not `specified <https://docs.yottadb.com/AdminOpsGuide/dbrepl.html#connectparams-hard-tries-hard-tries-period-soft-tries-period-alert-time-heartbeat-period-max-heartbeat-wait>`_. Therefore, if the update rate from primary to secondary is constant, the reported backlog will follow a sawtooth shape, ramping up between heartbeats, and falling on each heartbeat. In the exercises below, wait about 20 seconds after each update before you run a SHOWBACKLOG command, or shut down replication on a secondary, so that a heartbeat has reported the update as acknowledged. Otherwise, the numbers you see may differ from those shown.

Now create an update in Santiago.

.. parsed-literal::

   YDB>\ **set ^Weather("Santiago",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Snowing"**

Verify that it is replicated in Paris and Melbourne.

.. parsed-literal::

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Melbourne",67765,21999)="Stormy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"
   ^Weather("Santiago",67768,53547)="Snowing"

   YDB>

To simulate a failure with a backlog, first shut down replication in Melbourne, and then make an update in Santiago. In Melbourne:

.. parsed-literal::

   ydbuser@melbourne:~$ **jnlex/replicating_stop**
   Sat Jul 18 04:53:36 2026 : Forcing immediate shutdown
   Sat Jul 18 04:53:36 2026 : Initiating shut down
   Sat Jul 18 04:53:37 2026 : Receive pool shared memory removed
   Sat Jul 18 04:53:37 2026 : Receive pool semaphore removed
   Sat Jul 18 04:53:37 2026 : Forcing immediate shutdown
   Sat Jul 18 04:53:37 2026 : Initiating SHUTDOWN operation on source server pid [1073] for secondary instance [dummy]
   Sat Jul 18 04:53:37 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Sat Jul 18 04:53:38 2026 : Journal pool shared memory removed
   Sat Jul 18 04:53:38 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@melbourne:~$

In Santiago:

.. parsed-literal::

   YDB>\ **set ^Weather("Santiago",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Blizzards"**

   YDB>\ **zsystem "$ydb_dist/mupip replicate -source -showbacklog"**
   Fri Jul 17 14:54:54 2026 : Initiating SHOWBACKLOG operation on source server pid [1035] for secondary instance [paris]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 6
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 6
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 6
   %YDB-I-SRCBACKLOGSTATUS, Instance paris is behind by 0 transaction(s)
   Fri Jul 17 14:54:54 2026 : Initiating SHOWBACKLOG operation on source server pid [1040] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 6
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 5
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 5
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne is behind by 1 transaction(s)

   YDB>

Notice that there is a backlog to Melbourne, but none to Paris. Wait about 20 seconds to allow the heartbeat to report that Paris has acknowledged the update. Now shut down replication in Paris and make another update in Santiago. Verify that there is a backlog of 1 to Paris and 2 to Melbourne.

In Paris:

.. parsed-literal::

   ydbuser@paris:~$ **jnlex/replicating_stop**
   Fri Jul 17 20:56:20 2026 : Forcing immediate shutdown
   Fri Jul 17 20:56:20 2026 : Initiating shut down
   Fri Jul 17 20:56:21 2026 : Receive pool shared memory removed
   Fri Jul 17 20:56:21 2026 : Receive pool semaphore removed
   Fri Jul 17 20:56:21 2026 : Forcing immediate shutdown
   Fri Jul 17 20:56:21 2026 : Initiating SHUTDOWN operation on source server pid [991] for secondary instance [dummy]
   Fri Jul 17 20:56:21 2026 : Waiting for upto [270] seconds for the source server to shutdown
   Fri Jul 17 20:56:22 2026 : Journal pool shared memory removed
   Fri Jul 17 20:56:22 2026 : Journal pool semaphore removed
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/brunnich.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/yottadb.dat successfully rundown
   %YDB-I-MUFILRNDWNSUC, File /home/ydbuser/jnlex/linnaeus.dat successfully rundown
   ydbuser@paris:~$

In Santiago:

.. parsed-literal::

   YDB>\ **set ^Weather("Santiago",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Cloudy"**

   YDB>\ **zsystem "$ydb_dist/mupip replicate -source -showbacklog"**
   Fri Jul 17 14:57:23 2026 : Initiating SHOWBACKLOG operation on source server pid [1035] for secondary instance [paris]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 7
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 6
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 6
   %YDB-I-SRCBACKLOGSTATUS, Instance paris is behind by 1 transaction(s)
   Fri Jul 17 14:57:23 2026 : Initiating SHOWBACKLOG operation on source server pid [1040] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 7
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 5
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 5
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne is behind by 2 transaction(s)

   YDB>

Note that Paris is behind by one transaction, and Melbourne is behind by two transactions.

Now crash Santiago. You have a choice of bringing up Paris or Melbourne. If you don't have time to make a decision as to which replicating instance to make the new primary, just choose the most convenient. If you have time to make a decision, you can see which one is further ahead by looking at the "Region Seqno" field in the database file header with DSE (in a multi-region database, you need to look at all replicated regions and take the maximum).

In Paris:

.. parsed-literal::

   ydbuser@paris:~$ **$ydb_dist/dse all -dump 2>&1 | grep "Region Seqno"**
     Replication State                              ON  Region Seqno            0x0000000000000005
     Replication State                              ON  Region Seqno            0x0000000000000007
     Replication State                              ON  Region Seqno            0x0000000000000005
   ydbuser@paris:~$

and in Melbourne:

.. parsed-literal::

   ydbuser@melbourne:~$ **$ydb_dist/dse all -dump 2>&1 | grep "Region Seqno"**
     Replication State                              ON  Region Seqno            0x0000000000000005
     Replication State                              ON  Region Seqno            0x0000000000000006
     Replication State                              ON  Region Seqno            0x0000000000000005
   ydbuser@melbourne:~$

Since the larger Region Seqno is 0x7 (region DEFAULT in Paris), that is the preferred new originating primary instance. So, make Paris the new originating primary, replicating to Melbourne, and to Santiago when it comes back up.

.. parsed-literal::

   ydbuser@paris:~$ **mupip replicate -source -start -instsecondary=melbourne -secondary=10.0.2.2:6000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_melbourne_`date +%Y%m%d%H%M%S`.log**
   Fri Jul 17 21:08:07 2026 : Initiating START of source server for secondary instance [melbourne]
   ydbuser@paris:~$ **mupip replicate -source -start -instsecondary=santiago -secondary=10.0.2.2:3000 -buffsize=1048576 -log=/home/ydbuser/jnlex/source_santiago_`date +%Y%m%d%H%M%S`.log**
   Fri Jul 17 21:08:50 2026 : Initiating START of source server for secondary instance [santiago]
   ydbuser@paris:~$

On Melbourne, perform the MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC operation and start operation as a replicating instance.

.. parsed-literal::

   ydbuser@melbourne:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Sat Jul 18 05:09:12 2026
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Sat Jul 18 05:09:12 2026
   Sat Jul 18 05:09:12 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Sat Jul 18 05:09:12 2026 : Waiting for a connection...
   Sat Jul 18 05:09:12 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Sat Jul 18 05:09:12 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:43330
   Sat Jul 18 05:09:12 2026 : Sending REPL_FETCH_RESYNC message with seqno 6 [0x6]
   Sat Jul 18 05:09:12 2026 : Source and Receiver sides have same endianness
   Sat Jul 18 05:09:12 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_melbourne_20260717210807.log; Source Server PID = 1733
   Sat Jul 18 05:09:12 2026 : Received REPL_NEED_INSTINFO message from primary instance [paris]
   Sat Jul 18 05:09:12 2026 : Sending REPL_INSTINFO message
   Sat Jul 18 05:09:12 2026 : Received REPL_NEED_HISTINFO message for Seqno 6 [0x6]
   Sat Jul 18 05:09:12 2026 : Sending REPL_HISTINFO message with seqno 5 [0x5]
   Sat Jul 18 05:09:12 2026 : History sent : Start Seqno = 5 [0x5] : Stream Seqno = 0 [0x0] : Root Primary = [santiago] : Cycle = [1] : Creator pid = 1035 : Created time = 1784139518 [0x6a57cefe] : History number = 3 : Prev History number = 2 : Stream # = 0 : History type = 1
   Sat Jul 18 05:09:12 2026 : Received REPL_RESYNC_SEQNO message
   Sat Jul 18 05:09:12 2026 : Received RESYNC SEQNO is 6 [0x6]
   %YDB-I-MUJNLSTAT, Backward processing started at Sat Jul 18 05:09:12 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 6 [0x0000000000000006]
   %YDB-I-MUJNLSTAT, Before image applying started at Sat Jul 18 05:09:12 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026199050912
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026199050912
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026199050912
   %YDB-I-MUJNLSTAT, Forward processing started at Sat Jul 18 05:09:12 2026
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 6 [0x0000000000000006]
   %YDB-I-FILENOTCREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260718050912.txt not created
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Sat Jul 18 05:09:12 2026
   ydbuser@melbourne:~$ **jnlex/replicating_start**
   Sat Jul 18 05:09:32 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@melbourne:~$

Perform an update in Paris and check backlogs. Note that the backlog to Melbourne is zero. Since Santiago is down, the backlog to Santiago is not meaningful.

.. parsed-literal::

   YDB>\ **set ^Weather("Paris",$Piece($Horolog,",",1),$Piece($Horolog,",",2))="Heat Wave"**

   YDB>\ **zsystem "$ydb_dist/mupip replicate -source -showbacklog"**
   Fri Jul 17 21:14:56 2026 : Initiating SHOWBACKLOG operation on source server pid [1744] for secondary instance [santiago]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 7
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 1
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 0
   %YDB-I-SRCBACKLOGSTATUS, Instance santiago has not acknowledged 7 transaction(s)
   Fri Jul 17 21:14:56 2026 : Initiating SHOWBACKLOG operation on source server pid [1733] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 7
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 7
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 7
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne is behind by 0 transaction(s)

   YDB>

Verify that Melbourne has received the update that Paris is having a Heat Wave.

.. parsed-literal::

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Melbourne",67765,21999)="Stormy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"
   ^Weather("Paris",67768,76290)="Heat Wave"
   ^Weather("Santiago",67768,53547)="Snowing"
   ^Weather("Santiago",67768,53681)="Blizzards"

   YDB>

Now boot the Santiago virtual machine, simulating it coming up after repairs, and perform a MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC. Note that the unreplicated transaction file :code:`/home/ydbuser/jnlex/Unreplic_Trans_Report_20260717152123.txt` has data in it, the update that had not been replicated to Paris when Santiago crashed.

.. parsed-literal::

   ydbuser@santiago:~$ **source jnlex/jnlex_env**
   ydbuser@santiago:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Fri Jul 17 15:21:23 2026
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Fri Jul 17 15:21:23 2026
   Fri Jul 17 15:21:23 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Fri Jul 17 15:21:23 2026 : Waiting for a connection...
   Fri Jul 17 15:21:24 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Fri Jul 17 15:21:24 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:37628
   Fri Jul 17 15:21:24 2026 : Sending REPL_FETCH_RESYNC message with seqno 7 [0x7]
   Fri Jul 17 15:21:24 2026 : Source and Receiver sides have same endianness
   Fri Jul 17 15:21:24 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_santiago_20260717211350.log; Source Server PID = 1744
   Fri Jul 17 15:21:24 2026 : Received REPL_NEED_INSTINFO message from primary instance [paris]
   Fri Jul 17 15:21:24 2026 : Sending REPL_INSTINFO message
   Fri Jul 17 15:21:24 2026 : Received REPL_NEED_HISTINFO message for Seqno 7 [0x7]
   Fri Jul 17 15:21:24 2026 : Sending REPL_HISTINFO message with seqno 5 [0x5]
   Fri Jul 17 15:21:24 2026 : History sent : Start Seqno = 5 [0x5] : Stream Seqno = 0 [0x0] : Root Primary = [santiago] : Cycle = [1] : Creator pid = 1035 : Created time = 1784139518 [0x6a57cefe] : History number = 3 : Prev History number = 2 : Stream # = 0 : History type = 1
   Fri Jul 17 15:21:24 2026 : Received REPL_RESYNC_SEQNO message
   Fri Jul 17 15:21:24 2026 : Received RESYNC SEQNO is 7 [0x7]
   %YDB-I-MUJNLSTAT, Backward processing started at Fri Jul 17 15:21:24 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 7 [0x0000000000000007]
   %YDB-I-MUJNLSTAT, Before image applying started at Fri Jul 17 15:21:24 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026198152124
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026198152124
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026198152124
   %YDB-I-MUJNLSTAT, Forward processing started at Fri Jul 17 15:21:24 2026
   %YDB-I-FILECREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260717152123.txt created
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 7 [0x0000000000000007]
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Fri Jul 17 15:21:24 2026
   ydbuser@santiago:~$ **cat /home/ydbuser/jnlex/Unreplic_Trans_Report_20260717152123.txt**
   YDBJEX08 ROLLBACK PRIMARY santiago
   05\67768,53839\76\1788\0\7\0\0\0\0\^Weather("Santiago",67768,53839)="Cloudy"
   ydbuser@santiago:~$

.. note::

   YottaDB reports what the unreplicated updates were and resynchronizes the database; it is up to the application to reconcile the rolled-off unreplicated updates. YottaDB provides a `$zqgblmod() <../ProgrammersGuide/functions.html#zqgblmod-function>`_ M function that an application can use to help with the reconciliation. If your application uses :code:`$zqgblmod()`, review the MUPIP REPLICATE SOURCE NEEDRESTART and MUPIP REPLICATE SOURCE LOSTTNCOMPLETE commands described in `Switchover Possibilities in an A -> B replication configuration <../AdminOpsGuide/dbrepl.html#switchover-poss-a-b-repl>`_ to ensure that :code:`$zqgblmod()` reports accurate information. In any case, if you intend to use replication in an application to provide business continuity, you need to include steps to reconcile lost transactions.

Santiago can now start as a replicating instance and its database catches up with the heat wave reported by Paris.

.. parsed-literal::

   ydbuser@santiago:~$ **jnlex/replicating_start**
   Fri Jul 17 15:27:36 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@santiago:~$ **yottadb -direct**

   YDB>\ **zwrite ^Weather**
   ^Weather("Melbourne",67765,20649)="Balmy"
   ^Weather("Melbourne",67765,21999)="Stormy"
   ^Weather("Paris",67764,73143)="Rainy"
   ^Weather("Paris",67764,76630)="Sunny"
   ^Weather("Paris",67768,76290)="Heat Wave"
   ^Weather("Santiago",67768,53547)="Snowing"
   ^Weather("Santiago",67768,53681)="Blizzards"

   YDB>

Shut down the replicating secondary instances - Santiago and Melbourne in the example above - and use the originating primary instance (Paris) for the backup exercises.

.. _backup:

------
Backup
------

Backup when an application is not running is straightforward - just copy the database files. Backup when an application is operating normally, without impacting the application (except, of course, for the additional IO load of the backup activity) is easy with YottaDB, and can be accomplished in two ways, one non-YottaDB and the other YottaDB:

- The non-YottaDB way is to use a disk mirror (e.g., RAID or SAN). Issue a `MUPIP FREEZE <../AdminOpsGuide/dbmgmt.html#mupip-freeze>`_ to momentarily freeze updates and flush updates to disk. Then break the mirror and release the freeze. After backing up the mirror, rebuild it, and let it "catch up." This is not discussed further here.

- The YottaDB way: a transaction-consistent backup of an entire multi-region database can be accomplished with a single YottaDB `MUPIP BACKUP <../AdminOpsGuide/dbmgmt.html#mupip-backup>`_ command. There are numerous options to satisfy virtually every type of backup need.

.. note::

   As a protection against operational mishaps, database files store their current journal file name in the database file header and journal file headers store their database file names. Copying database files when they are not open, or taking a snapshot with a MUPIP FREEZE will create database file copies that include journal file names. As this weakens the protection, consider a `MUPIP SET NOJOURNAL <../AdminOpsGuide/ydbjournal.html#set-action-qualifiers>`_ on copied database files to wipe journal file names from the file headers of copied database files. `MUPIP BACKUP BACKUPDBJNL=DISABLE <../AdminOpsGuide/dbmgmt.html#mupip-backup-bkupdbjnl>`_ also provides this option.

+++++++++++++++++
Exercise - Backup
+++++++++++++++++

This exercise demonstrates backups that preserve transaction consistency in a multi-region database with a simulated application that performs transactions that span multiple database regions. The database created in the exercises so far has three regions, CRUSTACEANS, DEFAULT, and MAMMALS. Until externally terminated, each process in the simulated workload has an infinite loop that makes updates inside a transaction to all three regions as follows:

.. The backslashes before each ^ in the block below render as nothing. Without them the block has no markup,
   and Sphinx would syntax highlight it instead of showing it like the other parsed-literal blocks.

.. parsed-literal::

   Loop forever (until terminated by an external signal like Ctrl-C or a kill from the shell)
    Start transaction
      Get lasttime, the last subscript of \^Horse()
      Get the time in microseconds since January 1, 1970 00:00:00 UTC; if it is not greater than lasttime, use lasttime+1
      Generate a random number
      Set \^Delta(time) to the random number
      Set \^Crab(time) to the value of \^Crab(lasttime) minus the random number, where lasttime is the previous subscript for \^Crab()
      Set \^Horse(time) to the value of \^Horse(lasttime) plus the random number
    Commit the transaction
    Hang for half a second

Since each process reads its own clock, a process that reads an earlier time can commit its transaction after a process that reads a later time. Using lasttime+1 in that case ensures that each transaction adds nodes after the last existing nodes, rather than between existing nodes.

The database is initialized as follows:

.. The backslashes before each ^ in the block below render as nothing. Without them the block has no markup,
   and Sphinx would syntax highlight it instead of showing it like the other parsed-literal blocks.

.. parsed-literal::

   Delete existing trees for \^Crab, \^Delta and \^Horse
   Initialize \^Crab(0) and \^Horse(0) to zero

Even when multiple concurrent simulated application processes are running and updating the database, regardless of the language in which each application process is written, ACID properties require:

- The series of :code:`time` (:code:`time>0`) subscripts for :code:`^Delta()`, :code:`^Crab()` and :code:`^Horse()` to be the same.
- For the :code:`time` subscripts for which nodes exist:

  - The sum of :code:`^Crab(time)` and :code:`^Horse(time)` to be zero.
  - :code:`^Horse(time)` to equal the sum of all the entries for :code:`^Delta()` through :code:`^Delta(time)`.

ACID properties require the above to be satisfied for any transaction-consistent backup of the database.

Work with whichever instance was your last originating instance; if you followed the replication exercise above, this is the Paris instance. This is mostly a matter of convenience - as you know from the replication exercises, any instance can be switched to a primary role, and other instances can be switched to secondary roles.

Use :code:`mkdir jnlex/backup` to create a subdirectory where you can put your backups.

.. note::

   If you shut down and restarted the Paris instance after the previous exercise, you will need to run a MUPIP JOURNAL ROLLBACK BACKWARD if you did not shut it down cleanly. Even if you shut it down cleanly, that is a safe command to run. Then, you will need to start at least one Source Server. If you did not shut down the Paris instance, just continue using it.

Download an initialization program in any of these languages: C, Go, Lua, M, Node.js, Perl, Python or Rust. **You only need one.**

To use the C initialization program, download `xyzInitC.c <./xyzInitC.c>`_, compile and run it:

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitC.c**
   ydbuser@paris:~$ **gcc $(pkg-config --libs --cflags yottadb) -o xyzInitC xyzInitC.c -lyottadb**
   ydbuser@paris:~$ **./xyzInitC**
   ydbuser@paris:~$

To use the Go initialization program, download `xyzInitGo.go <./xyzInitGo.go>`_, compile and run it:

.. parsed-literal::

   ydbuser@paris:~$ **mkdir xyzInitGo ; cd xyzInitGo**
   ydbuser@paris:~/xyzInitGo$ **go mod init example.com/xyzInitGo**
   go: creating new go.mod: module example.com/xyzInitGo
   ydbuser@paris:~/xyzInitGo$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitGo.go**
   ydbuser@paris:~/xyzInitGo$ **go mod tidy**
   go: finding module for package lang.yottadb.com/go/yottadb/v2
   go: found lang.yottadb.com/go/yottadb/v2 in lang.yottadb.com/go/yottadb/v2 v2.0.6
   ydbuser@paris:~/xyzInitGo$ **go build xyzInitGo.go**
   ydbuser@paris:~/xyzInitGo$ **./xyzInitGo**
   ydbuser@paris:~/xyzInitGo$ **cd**
   ydbuser@paris:~$

To use the Lua initialization program, download `xyzInitLua.lua <./xyzInitLua.lua>`_ and run it:

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitLua.lua**
   ydbuser@paris:~$ **lua xyzInitLua.lua**
   ydbuser@paris:~$

To use the M initialization program, download `xyzInitM.m <./xyzInitM.m>`_ and run it:

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitM.m**
   ydbuser@paris:~$ **yottadb -run xyzInitM**
   ydbuser@paris:~$

To use the Node.js initialization program, download `xyzInitNode.js <./xyzInitNode.js>`_ and run it.

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitNode.js**
   ydbuser@paris:~$ **ln --symbolic --force node_modules/nodem/src/v4wNode.m ./**
   ydbuser@paris:~$ **node xyzInitNode.js**
   ydbuser@paris:~$

To use the Perl initialization program, download `xyzInitPerl.pl <./xyzInitPerl.pl>`_, make it executable and run it:

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitPerl.pl**
   ydbuser@paris:~$ **chmod +x xyzInitPerl.pl**
   ydbuser@paris:~$ **./xyzInitPerl.pl**

To use the Python initialization program, download `xyzInitPython.py <./xyzInitPython.py>`_ and run it:

.. parsed-literal::

   ydbuser@paris:~$ **source .venv/bin/activate**
   (.venv) ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzInitPython.py**
   (.venv) ydbuser@paris:~$ **python3 xyzInitPython.py**
   (.venv) ydbuser@paris:~$ **deactivate**
   ydbuser@paris:~$

To use the Rust initialization program, download and run `xyzInitRust.rs <https://gitlab.com/YottaDB/Lang/YDBRust/-/blob/master/examples/xyzInitRust.rs>`_:

.. parsed-literal::

   ydbuser@paris:~$ **cargo new --quiet xyzinit_rust**
   ydbuser@paris:~$ **cd xyzinit_rust/**
   ydbuser@paris:~/xyzinit_rust$ **echo 'yottadb = "2.0.0"' >> Cargo.toml**
   ydbuser@paris:~/xyzinit_rust$ **curl --silent --output src/main.rs https://gitlab.com/YottaDB/Lang/YDBRust/-/raw/master/examples/xyzInitRust.rs**
   ydbuser@paris:~/xyzinit_rust$ **export LD_LIBRARY_PATH=$ydb_dist**
   ydbuser@paris:~/xyzinit_rust$ **cargo run --quiet**
   ydbuser@paris:~/xyzinit_rust$ **cd**
   ydbuser@paris:~$

As a workload, eight simulated application processes will run concurrently, to create a simulated multi-process, multi-language workload.

.. parsed-literal::

   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransC.c**
   ydbuser@paris:~$ **gcc $(pkg-config --libs --cflags yottadb) -o xyzTransC xyzTransC.c -lyottadb**
   ydbuser@paris:~$ **mkdir xyzTransGo ; cd xyzTransGo**
   ydbuser@paris:~/xyzTransGo$ **go mod init example.com/xyzTransGo**
   go: creating new go.mod: module example.com/xyzTransGo
   ydbuser@paris:~/xyzTransGo$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransGo.go**
   ydbuser@paris:~/xyzTransGo$ **go mod tidy**
   go: finding module for package lang.yottadb.com/go/yottadb/v2
   go: found lang.yottadb.com/go/yottadb/v2 in lang.yottadb.com/go/yottadb/v2 v2.0.6
   ydbuser@paris:~/xyzTransGo$ **go build xyzTransGo.go**
   ydbuser@paris:~/xyzTransGo$ **cd**
   ydbuser@paris:~$
   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransLua.lua**
   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransM.m**
   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransNode.js**
   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransPerl.pl**
   ydbuser@paris:~$ **chmod +x xyzTransPerl.pl**
   ydbuser@paris:~$ **wget --quiet https://docs.yottadb.com/AcculturationGuide/xyzTransPython.py**
   ydbuser@paris:~$ **cargo new --quiet xyztrans_rust**
   ydbuser@paris:~$ **cd xyztrans_rust/**
   ydbuser@paris:~/xyztrans_rust$ **cat - >>Cargo.toml <<EOF**
   > **yottadb = "2.0.0"**
   > **rand = "0.9"**
   > **EOF**
   ydbuser@paris:~/xyztrans_rust$ **curl --silent --output src/main.rs https://gitlab.com/YottaDB/Lang/YDBRust/-/raw/master/examples/xyzTransRust.rs**
   ydbuser@paris:~/xyztrans_rust$ **export LD_LIBRARY_PATH=$ydb_dist**
   ydbuser@paris:~/xyztrans_rust$ **cargo build --quiet**
   ydbuser@paris:~/xyztrans_rust$ **cd**
   ydbuser@paris:~$

Now start the workload:

.. parsed-literal::

   ydbuser@paris:~$ **./xyzTransC &**
   [1] 1196
   ydbuser@paris:~$ **xyzTransGo/xyzTransGo &**
   [2] 1198
   ydbuser@paris:~$ **lua xyzTransLua.lua &**
   [3] 1200
   ydbuser@paris:~$ **yottadb -run xyzTransM &**
   [4] 1207
   ydbuser@paris:~$ **node xyzTransNode.js &**
   [5] 1208
   ydbuser@paris:~$ **./xyzTransPerl.pl &**
   [6] 1209
   ydbuser@paris:~$ **(source .venv/bin/activate ; python3 xyzTransPython.py ; deactivate) &**
   [7] 1211
   ydbuser@paris:~$ **(cd xyztrans_rust/target/debug ; ./xyztrans_rust) &**
   [8] 1214
   ydbuser@paris:~$

Note that the journal files (:code:`brunnich.mjl`, :code:`linnaeus.mjl`, and :code:`yottadb.mjl`) are growing, indicating an application actively updating the database:

.. parsed-literal::

   ydbuser@paris:~$ **ls -l jnlex/\*.mjl**
   -rw------- 1 ydbuser ydbuser 131072 Jun 13 13:13 jnlex/brunnich.mjl
   -rw-r--r-- 1 ydbuser ydbuser 131072 Jun 13 13:13 jnlex/linnaeus.mjl
   -rw-rw-rw- 1 ydbuser ydbuser 122880 Jun 13 13:13 jnlex/yottadb.mjl
   ydbuser@paris:~$ **ls -l jnlex/\*.mjl**
   -rw------- 1 ydbuser ydbuser 135168 Jun 13 13:13 jnlex/brunnich.mjl
   -rw-r--r-- 1 ydbuser ydbuser 131072 Jun 13 13:13 jnlex/linnaeus.mjl
   -rw-rw-rw- 1 ydbuser ydbuser 126976 Jun 13 13:13 jnlex/yottadb.mjl
   ydbuser@paris:~$

Take a backup of the database.

.. parsed-literal::

   ydbuser@paris:~$ **mupip backup -nojournal -replinstance=jnlex/backup/yottadb.repl "\*" jnlex/backup/**
   %YDB-I-BACKUPREPL, Replication Instance file /home/ydbuser/jnlex/yottadb.repl backed up in file /home/ydbuser/jnlex/backup/yottadb.repl
   %YDB-I-BACKUPSEQNO, Journal Seqnos up to 0x00000000000009A4 are backed up
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026215214830
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/brunnich.mjl created for region CRUSTACEANS with BEFORE_IMAGES
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026215214830
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/yottadb.mjl created for region DEFAULT with BEFORE_IMAGES
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026215214830
   %YDB-I-JNLCREATE, Journal file /home/ydbuser/jnlex/linnaeus.mjl created for region MAMMALS with BEFORE_IMAGES
   %YDB-I-JNLSTATE, Journaling state for database file /home/ydbuser/jnlex/backup//brunnich.dat is now DISABLED
   %YDB-I-JNLSTATE, Journaling state for database file /home/ydbuser/jnlex/backup//yottadb.dat is now DISABLED
   %YDB-I-JNLSTATE, Journaling state for database file /home/ydbuser/jnlex/backup//linnaeus.dat is now DISABLED
   %YDB-I-BACKUPDBFILE, DB file /home/ydbuser/jnlex/brunnich.dat backed up in file /home/ydbuser/jnlex/backup//brunnich.dat
   %YDB-I-BACKUPTN, Transactions from 0x0000000000000001 to 0x0000000000000997 are backed up
   %YDB-I-BACKUPDBFILE, DB file /home/ydbuser/jnlex/yottadb.dat backed up in file /home/ydbuser/jnlex/backup//yottadb.dat
   %YDB-I-BACKUPTN, Transactions from 0x0000000000000001 to 0x00000000000009B8 are backed up
   %YDB-I-BACKUPDBFILE, DB file /home/ydbuser/jnlex/linnaeus.dat backed up in file /home/ydbuser/jnlex/backup//linnaeus.dat
   %YDB-I-BACKUPTN, Transactions from 0x0000000000000001 to 0x0000000000000997 are backed up
   %YDB-I-BACKUPSUCCESS, Backup completed successfully
   ydbuser@paris:~$

After the backup is completed, you can terminate the application processes updating the database; they have done their part for the exercise. Terminating the processes produces some error messages that you can ignore because YottaDB shuts down databases cleanly with a :code:`kill` (note that :code:`kill -9` should be avoided).

.. parsed-literal::

   ydbuser@paris:~$ **kill %{1..8}**
   %YDB-F-FORCEDHALT, Image HALTed by MUPIP STOP
   [1]   Exit 241                ./xyzTransC
   [3]   Exit 241                lua xyzTransLua.lua
   [7]-  Terminated              ( source .venv/bin/activate; python3 xyzTransPython.py; deactivate )
   ydbuser@paris:~$ %YDB-F-FORCEDHALT, Image HALTed by MUPIP STOP
   panic: Fatal signal 15 (terminated) occurred

   goroutine 17 [running, locked to thread]:
   lang.yottadb.com/go/yottadb/v2.signalExitCallback(0xf)
	   /home/ydbuser/go/pkg/mod/lang.yottadb.com/go/yottadb/v2@v2.0.8/signal.go:443 +0xba

   [2]   Exit 2                  xyzTransGo/xyzTransGo
   [4]   Exit 241                /usr/local/lib/yottadb/r206/yottadb -run xyzTransM
   [5]   Exit 1                  node xyzTransNode.js
   [6]-  Exit 241                ./xyzTransPerl.pl
   [8]+  Exit 241                ( cd xyztrans_rust/target/debug; ./xyztrans_rust )
   ydbuser@paris:~$ **jobs**
   ydbuser@paris:~$

Now, let's verify the transaction integrity of the backup. In order to do that, we will need to set environment variables for YottaDB to access the backed-up database. Copy the :code:`jnlex_env` and :code:`yottadb.gld` files from the :code:`jnlex` directory to the :code:`jnlex/backup` directory, renaming the former to :code:`jnlex_bak_env` to avoid confusion. Edit :code:`jnlex_bak_env` to set the :code:`ydb_dir` environment variable to point to the :code:`backup` subdirectory. Since the security exercise changed the Segments of the global directory to use absolute file names in :code:`/home/ydbuser/jnlex`, the copied global directory still points to the database files of the running instance. Use GDE to change the Segments of the copied global directory to use :code:`$ydb_dir`, so that it points to the database files in the :code:`backup` subdirectory.

.. parsed-literal::

   ydbuser@paris:~$ **cd jnlex/backup**
   ydbuser@paris:~/jnlex/backup$ **cp ../jnlex_env jnlex_bak_env**
   ydbuser@paris:~/jnlex/backup$ **cp ../yottadb.gld ./**
   ydbuser@paris:~/jnlex/backup$ **nano jnlex_bak_env**
   ydbuser@paris:~/jnlex/backup$ **cat jnlex_bak_env**
   export ydb_dist=$(dirname $(realpath /usr/local/bin/ydb))
   export ydb_routines=". $ydb_dist/libyottadbutil.so"
   export ydb_dir=$HOME/jnlex/backup
   export ydb_gbldir=$ydb_dir/yottadb.gld
   export ydb_chset=M
   export ydb_readline=1
   export ydb_repl_instance=$ydb_dir/yottadb.repl
   export ydb_repl_instname=paris
   alias yottadb=$ydb_dist/yottadb
   alias mupip=$ydb_dist/mupip
   ydbuser@paris:~/jnlex/backup$ **source jnlex_bak_env**
   ydbuser@paris:~/jnlex/backup$ **yottadb -run GDE**
   %GDE-I-LOADGD, Loading Global Directory file
	   /home/ydbuser/jnlex/backup/yottadb.gld
   %GDE-I-VERIFY, Verification OK


   GDE> **change -segment DEFAULT -file=$ydb_dir/yottadb.dat**
   GDE> **change -segment CRUSTACEANS -file=$ydb_dir/brunnich.dat**
   GDE> **change -segment MAMMALS -file=$ydb_dir/linnaeus.dat**
   GDE> **exit**
   %GDE-I-VERIFY, Verification OK

   %GDE-I-GDUPDATE, Updating Global Directory file
	   /home/ydbuser/jnlex/backup/yottadb.gld
   ydbuser@paris:~/jnlex/backup$ **cd**
   ydbuser@paris:~$

Notice that the MUPIP BACKUP operation has created three database files and a replication instance file. If you want to create a new instance, e.g., Kathmandu, you can use these backed-up database and replication instance files.

Download a program to verify that ACID properties are preserved in the backed-up database, your choice of programs in C (`xyzVerifyC.c <./xyzVerifyC.c>`_), Go (`xyzVerifyGo.go <./xyzVerifyGo.go>`_), Lua (`xyzVerifyLua.lua <./xyzVerifyLua.lua>`_), M (`xyzVerifyM.m <./xyzVerifyM.m>`_), Node.js (`xyzVerifyNode.js <xyzVerifyNode.js>`_), Perl (`xyzVerifyPerl.pl <./xyzVerifyPerl.pl>`_), Python (`xyzVerifyPython.py <./xyzVerifyPython.py>`_) or Rust (`xyzVerifyRust.rs <https://gitlab.com/YottaDB/Lang/YDBRust/-/blob/master/examples/xyzVerifyRust.rs>`_). Build and run them as you did with previous examples for the programs of your selected language.

Although all eight are shown here, as with initialization, you only need one. The example below assumes that the Go and Rust programs were built in :code:`xyzVerifyGo` and :code:`xyzverify_rust` directories, as were :code:`xyzTransGo` and :code:`xyztrans_rust` above.

.. parsed-literal::




   ydbuser@paris:~$ **gcc $(pkg-config --libs --cflags yottadb) -o xyzVerifyC xyzVerifyC.c -lyottadb**
   ydbuser@paris:~$ **./xyzVerifyC**
   ACID test pass
   ydbuser@paris:~$ **xyzVerifyGo/xyzVerifyGo**
   ACID test pass
   ydbuser@paris:~$ **lua xyzVerifyLua.lua**
   ACID test pass

   ydbuser@paris:~$ **yottadb -run xyzVerifyM**
   ACID test pass
   ydbuser@paris:~$ **node xyzVerifyNode.js**
   ACID test pass
   ydbuser@paris:~$ **chmod +x xyzVerifyPerl.pl**
   ydbuser@paris:~$ **./xyzVerifyPerl.pl**
   ACID test pass
   ydbuser@paris:~$ **(source .venv/bin/activate ; python3 xyzVerifyPython.py ; deactivate)**
   ACID test pass

   ydbuser@paris:~$ **(cd xyzverify_rust/target/debug ; ./xyzverify_rust)**
   ACID test pass
   ydbuser@paris:~$

++++++++++++++++++++++++++++++++++++++++
Exercise - Replication Briefly Revisited
++++++++++++++++++++++++++++++++++++++++

During the backup exercise, the application was not replicating to Melbourne and Santiago. This would have created quite a backlog, reported by the MUPIP REPLICATE SOURCE SHOWBACKLOG command.

.. parsed-literal::

   ydbuser@paris:~$ **source jnlex/jnlex_env**
   ydbuser@paris:~$ **mupip replicate -source -showbacklog**
   Wed Aug 12 21:26:18 2026 : Initiating SHOWBACKLOG operation on source server pid [1548] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 18499
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 7
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 0
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne has not acknowledged 18499 transaction(s)
   Wed Aug 12 21:26:18 2026 : Initiating SHOWBACKLOG operation on source server pid [1545] for secondary instance [santiago]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 18499
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 7
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 0
   %YDB-I-SRCBACKLOGSTATUS, Instance santiago has not acknowledged 18499 transaction(s)
   ydbuser@paris:~$


Boot Melbourne. If it was not shut down cleanly, perform a MUPIP JOURNAL ROLLBACK BACKWARD FETCHRESYNC command to recover the database and resynchronize replication with Paris. As with MUPIP JOURNAL ROLLBACK BACKWARD (without FETCHRESYNC), this is a safe operation even if Melbourne was shut down cleanly.

Then execute the :code:`jnlex/replicating_start` script and notice that Melbourne catches up.

.. parsed-literal::

   ydbuser@melbourne:~$ **source jnlex/jnlex_env**
   ydbuser@melbourne:~$ **mupip journal -rollback -backward -fetchresync=4000 -losttrans=/home/ydbuser/jnlex/Unreplic_Trans_Report_`date +%Y%m%d%H%M%S`.txt "\*"**
   %YDB-I-MUJNLSTAT, Initial processing started at Thu Aug 13 05:30:16 2026
   %YDB-I-SHMREMOVED, Removed Shared Memory id 0 corresponding to file /home/ydbuser/jnlex/brunnich.dat
   %YDB-I-SHMREMOVED, Removed Shared Memory id 1 corresponding to file /home/ydbuser/jnlex/yottadb.dat
   %YDB-I-SHMREMOVED, Removed Shared Memory id 2 corresponding to file /home/ydbuser/jnlex/linnaeus.dat
   %YDB-I-MUJNLSTAT, FETCHRESYNC processing started at Thu Aug 13 05:30:16 2026
   Thu Aug 13 05:30:16 2026 : Assuming primary supports multisite functionality. Connecting using multisite communication protocol.
   Thu Aug 13 05:30:16 2026 : Waiting for a connection...
   Thu Aug 13 05:30:16 2026 : Connection established, using TCP send buffer size 87040 receive buffer size 131072
   Thu Aug 13 05:30:16 2026 : Connection information:: Local: ::ffff:10.0.2.15:4000 Remote: ::ffff:10.0.2.2:57536
   Thu Aug 13 05:30:16 2026 : Sending REPL_FETCH_RESYNC message with seqno 8 [0x8]
   Thu Aug 13 05:30:16 2026 : Source and Receiver sides have same endianness
   Thu Aug 13 05:30:16 2026 : Remote side source log file path is /home/ydbuser/jnlex/source_melbourne_20260811225207.log; Source Server PID = 1548
   Thu Aug 13 05:30:16 2026 : Received REPL_NEED_INSTINFO message from primary instance [paris]
   Thu Aug 13 05:30:16 2026 : Sending REPL_INSTINFO message
   Thu Aug 13 05:30:16 2026 : Received REPL_NEED_HISTINFO message for Seqno 8 [0x8]
   Thu Aug 13 05:30:16 2026 : Sending REPL_HISTINFO message with seqno 7 [0x7]
   Thu Aug 13 05:30:16 2026 : History sent : Start Seqno = 7 [0x7] : Stream Seqno = 0 [0x0] : Root Primary = [paris] : Cycle = [3] : Creator pid = 1019 : Created time = 1785780754 [0x6a70da12] : History number = 4 : Prev History number = 3 : Stream # = 0 : History type = 1
   Thu Aug 13 05:30:16 2026 : Received REPL_RESYNC_SEQNO message
   Thu Aug 13 05:30:16 2026 : Received RESYNC SEQNO is 8 [0x8]
   %YDB-I-MUJNLSTAT, Backward processing started at Thu Aug 13 05:30:16 2026
   %YDB-I-RESOLVESEQNO, Resolving until sequence number 8 [0x0000000000000008]
   %YDB-I-MUJNLSTAT, Before image applying started at Thu Aug 13 05:30:16 2026
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/brunnich.mjl is renamed to /home/ydbuser/jnlex/brunnich.mjl_2026225053017
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/linnaeus.mjl is renamed to /home/ydbuser/jnlex/linnaeus.mjl_2026225053017
   %YDB-I-FILERENAME, File /home/ydbuser/jnlex/yottadb.mjl is renamed to /home/ydbuser/jnlex/yottadb.mjl_2026225053017
   %YDB-I-MUJNLSTAT, Forward processing started at Thu Aug 13 05:30:17 2026
   %YDB-I-RLBKJNSEQ, Journal seqno of the instance after rollback is 8 [0x0000000000000008]
   %YDB-I-FILENOTCREATE, Lost transactions extract file /home/ydbuser/jnlex/Unreplic_Trans_Report_20260813053016.txt not created
   %YDB-S-JNLSUCCESS, Show successful
   %YDB-S-JNLSUCCESS, Verify successful
   %YDB-S-JNLSUCCESS, Rollback successful
   %YDB-I-MUJNLSTAT, End processing at Thu Aug 13 05:30:17 2026
   ydbuser@melbourne:~$ **jnlex/replicating_start**
   Thu Aug 13 05:30:41 2026 : Initiating START of source server for secondary instance [dummy]
   ydbuser@melbourne:~$

Notice that Paris now shows a zero backlog for Melbourne, but still has a large backlog for Santiago.

.. parsed-literal::

   ydbuser@paris:~$ **mupip replicate -source -showbacklog**
   Wed Aug 12 21:32:22 2026 : Initiating SHOWBACKLOG operation on source server pid [1548] for secondary instance [melbourne]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 18499
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 18499
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 18499
   %YDB-I-SRCBACKLOGSTATUS, Instance melbourne is behind by 0 transaction(s)
   Wed Aug 12 21:32:22 2026 : Initiating SHOWBACKLOG operation on source server pid [1545] for secondary instance [santiago]
   %YDB-I-LASTTRANS, Last transaction sequence number posted         : 18499
   %YDB-I-LASTTRANS, Last transaction sequence number sent           : 7
   %YDB-I-LASTTRANS, Last transaction sequence number acknowledged   : 0
   %YDB-I-SRCBACKLOGSTATUS, Instance santiago has not acknowledged 18499 transaction(s)
   ydbuser@paris:~$

If you like, you can similarly boot Santiago and show that it also clears the backlog automatically. Shut down the instances when you are done.

.. raw:: html

    <img referrerpolicy="no-referrer-when-downgrade" src="https://download.yottadb.com/AcculturationGuide.png" />
