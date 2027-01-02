# Configuring `clafersg` as a Web Tool Backend

The Clafer web tools pass `.cfr` source directly to `clafersg` (no `-m choco`
export required; see [MIGRATING_TO_JAVA.md](../MIGRATING_TO_JAVA.md) and the
[Choco-solver export consumer audit](../frontend/CHOCO_EXPORT_AUDIT.md)).

Backend settings live in `<host-tool-path>/Server/Backends/backends.json`.

## ClaferIDE

Example configuration for [ClaferIDE](https://github.com/gsdlab/ClaferIDE):

```json
{
    "backends": [
        {
            "id": "chocoIG",
            "label": "Choco-solver-based (IG + MOO)",
            "tooltip": "An instance generator and multi-objective optimizer based on the Choco-solver 6 library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--repl", "--prettify"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "scope_options": {
                "set_default_scope": {"command": "SetGlobalScope $value$\n", "label": "Default:", "argument": "--scope=$value$", "default_value": 1},
                "set_individual_scope": {"command": "setScope $clafer$ $value$\n"},
                "inc_all_scopes": {"command": "IncGlobalScope $value$\n", "label": "All:", "default_value": 1},
                "inc_individual_scope": {"command": "incScope $clafer$ $value$\n"},
                "produce_scope_file": {"command": "saveScopes\n"},
                "set_int_scope": {"command": "maxInt $value$\n", "label": "Max. integer:", "argument": "--maxint=$value$", "default_value": 127}
            },
            "control_buttons": [
                {"id": "next_instance", "command": "n\n", "label": "Next", "tooltip": "Next Instance"},
                {"id": "reload", "command": "r\n", "label": "Reload", "tooltip": "Reload the model preserving scopes and other settings"},
                {"id": "quit", "command": "q\n", "label": "Quit", "tooltip": "Exit the IG safely"}
            ],
            "presentation_specifics": {
                "prompt_title": "Choco> "
            }
        }
    ]
}
```

## ClaferMooVisualizer

Example configuration for [ClaferMooVisualizer](https://github.com/gsdlab/ClaferMooVisualizer):

```json
{
    "backends": [
        {
            "id": "choco_moo",
            "label": "Choco-solver-based (MOO with magnifier)",
            "tooltip": "A multi-objective optimizer based on the Choco-solver 6 library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--moo"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "optimization_options": {
                "set_int_scope": {"label": "Max. integer:", "argument": "--maxint=$value$", "default_value": 127},
                "set_default_scope": {"label": "Default scopes:", "argument": "--scope=$value$", "default_value": 25}
            }
        }
    ]
}
```

## ClaferConfigurator

Example configuration for [ClaferConfigurator](https://github.com/gsdlab/ClaferConfigurator):

```json
{
    "backends": [
        {
            "id": "chocoIG",
            "label": "Choco-solver-based (IG + MOO)",
            "tooltip": "An instance generator based on the Choco-solver 6 library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--repl"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "scope_options": {
                "set_default_scope": {"command": "SetGlobalScope $value$\n"},
                "set_individual_scope": {"command": "setScope $clafer$ $value$\n"},
                "inc_all_scopes": {"command": "IncGlobalScope $value$\n"},
                "inc_individual_scope": {"command": "incScope $clafer$ $value$\n"},
                "set_int_scope": {"command": "maxInt $value$\n", "default_value": 127}
            },
            "control_buttons": [
                {"id": "next_instance", "command": "n\n", "label": "Next", "tooltip": "Next Instance"},
                {"id": "reload", "command": "r\n", "label": "Reset", "tooltip": "Reset instance generation, applied scopes and other settings"},
                {"id": "quit", "command": "q\n", "label": "Quit", "tooltip": "Exit the IG safely"}
            ],
            "presentation_specifics": {
                "prompt_title": "",
                "no_more_instances": "No more instances found. Please consider increasing scopes"
            }
        }
    ]
}
```

## Notes

* Restart the web tool completely after editing `backends.json`.
* Once restarted, the backend appears in the **Backends** dropdown. If the tool fails to start, verify `backends.json` JSON syntax, check that the `clafersg.jar` path is accessible to the server process, and ensure execute permissions where required.
