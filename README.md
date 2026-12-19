# <a href="https://docs.trmregistry.com"><img src="https://github.com/RegestaItalia/trm-docs/raw/main/docs/assets/logo.png" height="40" alt="TRM"></a>

[![Contributor Covenant](https://img.shields.io/badge/Contributor%20Covenant-1.3.0-4baaaa.svg)](https://github.com/RegestaItalia/trm-docs/blob/main/CODE_OF_CONDUCT.md)
[![TRM License](https://img.shields.io/endpoint?url=https://trmregistry.com/public/shieldio/license/trm-rest)](https://trmregistry.com/package/trm-rest)
[![TRM Latest version](https://img.shields.io/endpoint?url=https://trmregistry.com/public/shieldio/version/trm-rest)](https://trmregistry.com/package/trm-rest)
[![TRM Installs](https://img.shields.io/endpoint?url=https://trmregistry.com/public/shieldio/downloads/trm-rest)](https://trmregistry.com/package/trm-rest)
[![View Code Wiki](https://assets.codewiki.google/readme-badge/static.svg)](https://codewiki.google/github.com/regestaitalia/trm-docs)

| 🚀 This project is funded and maintained by 🏦 | 🔗                                                             |
|-------------------------------------------------|----------------------------------------------------------------|
| Regesta S.p.A.                                  | [https://www.regestaitalia.eu/](https://www.regestaitalia.eu/) |
| Clarex S.r.l.                                   | [https://www.clarex.it/](https://www.clarex.it/)               |

**Minimum tested release**: SAP_BASIS 758 SP2

[trm-rest](https://trmregistry.com/package/trm-rest) is the REST wrapper of the server-side component of TRM.

🚚 **TRM (Transport Request Manager)** is an open-source package manager for SAP ABAP that publishes, installs, updates, and uninstalls versioned software through CTS transports.

<p align="center">
  <img src="https://github.com/RegestaItalia/trm-docs/raw/main/docs/assets/logo.png" alt="TRM Logo" />
</p>

TRM introduces **package-based software delivery** to the SAP ecosystem, bringing with it semantic versioning, dependency management, and automated deployment activities.

# Architecture Overview

It acts as a lightweight HTTP layer on top of **trm-server**, exposing the same APIs via REST (instead of RFC).

```
                  ┌──────────────────────────┐
                  │        TRM Client        │
                  └─────────────┬────────────┘
                                │
                                │  HTTP / REST
                                ▼
                  ┌──────────────────────────┐
                  │         trm-rest         │
                  │   (REST Wrapper Layer)   │
                  └─────────────┬────────────┘
                                │
                                │  TRM APIs
                                ▼
                  ┌──────────────────────────┐
                  │        trm-server        │
                  │    (Installed on SAP)    │
                  └─────────────┬────────────┘
                                │
                                │  Native SAP APIs
                                ▼
                  ┌──────────────────────────┐
                  │        SAP System        │
                  └──────────────────────────┘
```


# Documentation

Full documentation can be seen at [https://docs.trmregistry.com](https://docs.trmregistry.com).

# Basic Usage

In a typical scenario, TRM Client connects to a SAP system through a **System Connector** (RFC SDK, REST, BTP, etc.).  
After checking that **trm-server** is installed on the system, the client uses its APIs to perform secure and controlled transport export and import operations.  
If not installed, the client can still communicate directly with the SAP system, but with limited capabilities and without extended TRM features.

---

# Rest setup

**trm-rest** is the REST wrapper for **trm-server**.

It acts as the secure bridge between the **SAP application server** and the **TRM client**.

It exposes the APIs that allow TRM to import/export transports, and, as a consequence, it must be installed **only** on source and target systems, as its not required on any other system in the landscape.

<!-- START OF SETUP.MD -->
## First Installation

The first installation must be performed using the [standalone installer](https://raw.githubusercontent.com/RegestaItalia/trm-server/refs/heads/main/ztrm_installer.prog.abap).

The **standalone installer** is a self-contained ABAP report that allows the installation of **trm-server** and **trm-rest**.<br>
The installer imports trm-server transports (and trm-rest transports, if necessary) into your system and automatically moves their objects into the temporary package(s) `$TRM`/`$TRM_*`, which it also creates.<br>
The installer does not import the **/ATRM/** namespace because trm-server and trm-rest are intended to be used as-is. If you need to modify their objects, consider [installing them via abapGit](#install-with-abapgit) instead.

After the initial installation, we recommend installing subsequent updates through TRM.

1. Download the report source code from [here](https://raw.githubusercontent.com/RegestaItalia/trm-server/refs/heads/main/ztrm_installer.prog.abap)
2. Open transaction `SE38` and create a new report called `ZTRM_INSTALLER`

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/se38_1.png" alt="SE38">
</p>

3. Give it a title and set the type to "Executable program"

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/se38_2.png" alt="SE38">
</p>

4. Save as a local object (or in temporary package `$TMP`)

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/se38_3.png" alt="SE38">
</p>

5. Paste or upload the report's source code, then activate it

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/se38_4.png" alt="SE38">
</p>

### Release file install (From file)

#### Download the releases

1. Go to [https://trmregistry.com](https://trmregistry.com) and search for [trm-server](https://trmregistry.com/package/trm-server)
2. On the release page, select **Download**
3. Download [trm-rest](https://trmregistry.com/package/trm-rest) too, if needed
4. Open SE38 and run `ZTRM_INSTALLER`
5. Select the file(s) downloaded
6. Execute the report and wait for the installation to complete (approximately 10 minutes)

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/offline.png" alt="ZTRM_INSTALLER">
</p>

Installation of either package can be performed at any time through this report. However, you should consider using a TRM client when upgrading `trm-server` or `trm-rest`.

<details>
  <summary>Online install (From registry)</summary><br>
The online installation is only possible if your system is allowed to connect to the external server <a href="https://trmregistry.com">https://trmregistry.com</a>.

<p align="center">
    <img src="https://raw.githubusercontent.com/RegestaItalia/trm-docs/main/docs/assets/server/online.png" alt="ZTRM_INSTALLER">
</p>

If you see the "Install certificates" button, then your system is missing the required certificates to trust <a href="https://trmregistry.com">https://trmregistry.com</a>.<br>
You should either install them manually (via STRUST) or let the report install them by pressing that button.<br>

Once certificates are installed, you can proceede with the install.

Installation of either package can be performed at any time through this report. However, you should consider using a TRM client when upgrading `trm-server` or `trm-rest`.<br>
</details>

### Authorize Users

Grant each SAP user who needs to use TRM authorization object `ZTRM_AUTH` with activity
`ACTVT = 16` (Execute), typically through an assigned role.

> For security reasons, TRM does not allow a user to execute its functions unless the user has this authorization.

### Verify RFC Authorization

To verify that a user has access to RFC functions:

1.  Log into the system as the user you want to test
2.  Execute function module `/ATRM/PING`

If the user is authorized, no errors should occur. If not authorized,
access will be denied.

## Install with abapGit

Because this package uses the **/ATRM/** namespace, installation through [abapGit](https://docs.abapGit.org/) requires a system with this namespace installed.

Installing via abapGit is **not recommended** unless you are planning to contribute new features or bug fixes.

### Demo systems

If you are running a **demo system**, you can use the following keys:

**Development key**: 18531191373370851361<br>
**Repair key**: 00211665563784583720

### Other systems

For abapGit to work, you need to generate a valid developer key using the [Development Namespace Application](https://me.sap.com/namespaces/opensource).

<!-- END OF SETUP.MD -->

## Long-running requests and the ICM timeout

Every TRM call over REST is an HTTP request that passes through the ICM of the SAP system, and the ICM ends a request whose processing takes longer than the processing timeout of its HTTP/HTTPS port: option `PROCTIMEOUT` of profile parameter `icm/server_port_<n>`, or `TIMEOUT` when `PROCTIMEOUT` isn't set. The default depends on the release and on the profile, and is often 60 seconds.

Some TRM operations can run longer than that on a large package or a slow system: releasing (exporting) a transport, importing, running post activities. When the ICM ends such a request, the TRM client gets an ICM timeout error, while the operation may still go on in the SAP system. RFC connections don't go through the ICM and have no such limit.

To check and raise the limit:

1. Open transaction `SMICM`, then **Goto** > **Services**: column **Proc. Timeout** shows the processing timeout of each port.
2. For the port TRM connects to (the one shown by transaction `/ATRM/REST`), raise `PROCTIMEOUT` in the instance profile (`RZ10`), for example `icm/server_port_0 = PROT=HTTPS,PORT=44300,TIMEOUT=60,PROCTIMEOUT=600`, keeping the port's other options as they are, then restart the ICM. A change made in `SMICM` (**Service** > **Change**) only lasts until the next restart.
3. If the client reaches the system through SAP Web Dispatcher, a reverse proxy or a load balancer, raise its request timeout too: the shortest timeout on the way applies.

---

# Contributing

Like every other TRM open-soruce projects, contributions are always welcomed ❤️.

Make sure to open an issue first.

Contributions will be merged upon approval.

[Click here](https://docs.trmregistry.com/#/CONTRIBUTING) for the full list of TRM contribution guidelines.

[<img src="https://trmregistry.com/public/contributors?image=true">](https://docs.trmregistry.com/#/?id=contributors)
