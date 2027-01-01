# AD4M Command Line Tools

![](screenshots/banner.png)

## Overview

The AD4M (Agent-Centric Distributed Application Meta-ontology) Command Line Tools provide powerful interfaces for interacting with the AD4M ecosystem. These tools enable developers to:

- Control and manage AD4M agents
- Create and manage perspectives (semantic data spaces)
- Work with languages (pluggable protocols)
- Build and join neighborhoods (shared spaces)
- Manage runtime configurations
- Debug and develop AD4M applications

The package includes two main executables:
- `ad4m`: A client for interacting with the AD4M executor
- `ad4m-executor`: The core executor that runs your AD4M agent

## Installation

### Prerequisites

#### Rust Version
Make sure you have `rustup` installed (follow instructions [here](https://www.rust-lang.org/tools/install)).
AD4M requires Rust version 1.84.0 or later. Install it using:
```bash
rustup install 1.84.0
rustup default 1.84.0
```

#### Rust WASM Target
For building Holochain DNAs (required for AD4M bootstrap languages), install the WASM target:
```bash
rustup target add wasm32-unknown-unknown
```

#### Go
AD4M depends on [Go](https://go.dev) version 1.22.0 or later.
Follow the installation instructions at [https://go.dev/doc/install](https://go.dev/doc/install).

Verify your Go installation:
```bash
go version  # Should show 1.22.0 or later
```

#### Platform-Specific Dependencies

##### macOS
Using [Homebrew](https://brew.sh/):
```bash
brew install protobuf cmake
```

##### Linux (Ubuntu / Debian)
```bash
sudo apt-get update
sudo apt-get install -y libgtk-3-dev webkit2gtk-4.0 libappindicator3-dev librsvg2-dev patchelf protobuf-compiler cmake fuse libfuse2 mesa-utils mesa-vulkan-drivers libsoup-3.0-dev javascriptcoregtk-4.1-dev webkit2gtk-4.1-dev librust-alsa-sys-dev
```

##### Windows
Using [Chocolatey](https://chocolatey.org/):
```bash
choco install strawberryperl protoc cmake curl cygwin gnuwin32-m4 msys2 make mingw
```

### Installing AD4M

Install the AD4M tools using Cargo:
```bash
cargo install ad4m
```

## Getting Started

1. Initialize the AD4M executor:
```bash
ad4m-executor init
```

2. Run the executor:
```bash
export AD4M_ADMIN_CREDENTIAL="$(cat /path/to/admin-credential)"   # required
ad4m-executor run
```

3. Claim an offer on an executor. The executor needs an operator recorded with `ad4m-executor init --operator <did:scid:coasys:1:…>` (the identity that issued the offer; the same `--data-path` as `run`). With no record the claim is refused `no-operator`. The admin credential goes in the socket URL. A plaintext `http://` or `ws://` executor that is not on loopback (`127.0.0.0/8`, `::1`, `localhost`) is refused unless `--allow-insecure-remote` is set. `https://` and loopback stay allowed.

```bash
ad4m-executor --executor-url https://executor.example:12000 claim '<offer>'
ad4m-executor --allow-insecure-remote --executor-url http://192.168.1.20:12000 claim '<offer>'
```

## Core Commands

### Agent Management

`agent generate`, `agent unlock` and `agent lock` send no stored capability
token, so on an executor with an admin credential they need `-a`:

```bash
# Generate a new agent
ad4m -a "$(cat <admin-credential-file>)" agent generate

# Unlock your agent
ad4m -a "$(cat <admin-credential-file>)" agent unlock

# View agent status
ad4m agent status

# View your agent info
ad4m agent me

# Lock your agent
ad4m -a "$(cat <admin-credential-file>)" agent lock

# Watch agent status changes
ad4m agent watch
```

### Perspectives
```bash
# Pick a perspective interactively
ad4m perspectives

# Query links in a perspective
ad4m perspectives query-links <perspective-UUID>

# Watch perspective changes in real-time
ad4m perspectives watch <perspective-UUID>

# Add a new perspective
ad4m perspectives add <name>

# Add links to a perspective
ad4m perspectives add-link <perspective-UUID> <source> <predicate> <target>
```

### Languages
```bash
# List all installed languages
ad4m languages all

# Get info about a specific language
ad4m languages by-address <language-address>

# Publish a new language
ad4m languages publish <path> --name <name> --description <desc>

# Apply template and publish
ad4m languages apply-template-and-publish <source> <template-data>

# Remove a language
ad4m languages remove <address>
```

### Neighborhoods
```bash
# Create a new neighborhood
ad4m neighbourhoods create <perspective-UUID> <link-language>

# Join an existing neighborhood
ad4m neighbourhoods join <url>
```

### Runtime Management
```bash
# View runtime info
ad4m runtime info

# Manage trusted agents
ad4m runtime add-trusted-agents <agents...>
ad4m runtime delete-trusted-agents <agents...>
ad4m runtime trusted-agents

# Manage friends
ad4m runtime add-friends <agents...>
ad4m runtime remove-friends <agents...>
ad4m runtime friends

# View executor logs
ad4m log
```

### Expression Management
```bash
# Create a new expression
ad4m expression create <language-address> <content>

# Get expression details
ad4m expression get <url>

# Get raw expression data
ad4m expression get-raw <url>
```

## Interactive REPL

AD4M provides an interactive REPL (Read-Eval-Print Loop) for working with perspectives. The REPL supports both Prolog-style queries and direct commands for managing subjects and links.

To enter the REPL for a perspective:
```bash
ad4m perspectives repl <perspective-UUID>
```

### REPL Commands

#### Link Management
```
# Add a new link (status is required)
add_link(<source>, <predicate>, <status>, <target>)

# Get links with optional parameters
get_links(<source>, <predicate>, <target>)
# Use _ for any parameter to make it optional
# Call get_links() with no parameters to get all links

# Show all links (same as get_links())
all-links

#### Subject Management
```
# Create a new subject
new <class>(<base>)

# Set a property on a subject
subject(<base>)[<property>] = <value>

# Add a value to a collection property
subject(<base>)[<collection>] <= <value>

# View subject details
subject(<base>)
```

#### Class Management
```
# List all subject classes
classes

# Show the registered shape of a class (all classes without <class>)
shapes <class>
```

#### System Commands
```
# Show help
help

# Clear the screen
clear

# Show version information
version

# Exit the REPL
exit
```

#### Prolog Queries
The REPL also functions as a Prolog shell where you can run any valid Prolog query against the perspective's knowledge base.

Example queries:
```prolog
# Find all subjects of a class
subject(X, 'Person')

# Find properties of subjects
hasProperty(Subject, 'name', Name)

# Complex relationship queries
friend(X, Y), hobby(Y, 'coding')
```

## Advanced Usage

### Development Commands
```bash
# Publish a universe's bootstrap languages (see docs-src/pages/developer-guides/universes.mdx).
# The gateway takes the write only with its REPLACE_TOKEN: set it in AD4M_GATEWAY_TOKEN.
# Set AD4M_GATEWAY_TOKEN only for this run, never on an executor that serves agents.
ad4m-executor dev --universe <universe> generate-bootstrap <agent-path> <passphrase> <seed-proto>

# Test expression language
ad4m-executor dev publish-and-test-expression-language <language-path> <data>
```

For a complete list of commands and their options:
```bash
ad4m --help
```

## Contributing

Contributions to AD4M are welcome! Please read our contributing guidelines and submit pull requests to our repository.

## License

AD4M is licensed under the [CAL-1.0](LICENSE).

## More Information

For more information about AD4M:
- Visit our [official website](https://coasys.org/adam)
- Read the [core documentation](https://docs.ad4m.dev)
- Join our [community](https://discord.com/invite/fYGVM66jEz)

## Screenshots

![](screenshots/banner.png)

![](screenshots/query-links.png)
![](screenshots/watch.png)
