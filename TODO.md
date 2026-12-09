# Sprint 3
 - Main menu:
```
 > Saves
 New game
 Generate behavior model
 Help
 About
 Exit
```
 - Interacting with `New game` will open up a screen asking "Save path: <input-box-prefilled-with-"~/pea-soup-save-data/Untitled_game_<n>/">" and buttons "Create", "Create and Edit Config", and "Cancel"
 - Clicking "Create" will create the default game state, create a prefilled default config.data.lisp and start playing it
 - Clicking "Create and Edit Config" will create the game state, but instantly pauses it and opens the game's prefilled default config.data.lisp file
 - Clicking "Cancel" will return to Main menu

 Saves menu:
```
 [ Press `ENTER` to open, `Shift` + `ENTER` to see game data]
 Untitled_game_0
 Untitled_game_1
 Untitled_game_2
 My-stupid-game
 My-other-stupid-game
```
  - Opening any game will trigger an error screen "THIS GAME IS MISSING at <game-path>"

  - Game data menu:
```
 Path:
 <input-box-initialized-with-current-path: "/path/to/game/Untitled_game_0">

 > Save path
 Exit without saving
```
 - Interacting with `Save path` can result in a confirmation screen "Are you sure you want to change Path from <path-original> to <path-new> ?" with an "Yes" or "No" button options
    - Only shows up if the Path input box has been edited to be a different string value

 Pause menu:
```
 [ NOT SAVED ]

 Resume
 Save game
 Save new game
 Open config file
 Reload config file
```
  - `Save game`/`Save new game` will trigger dumping map and entity data to a `pea-soup-map` file
  - `Save new game` will trigger a dialog asking "Game folder path: <input-box>" to grab the directory the player intends to save to
      - if exists and is not empty: ask "Do you want to overwrite this folder's game contents ?"
      - if not exists: create the target directory
      - Then serialize the current `config.data.lisp` and the `pea-soup-map` for this game
  - `Open config file` may trigger a "Save this game first" dialogue with an "Ok" button
     - It will open the OS's default text editor on that game's `config.data.lisp` file
  - `Reload config file`
     - Reloads `config.data.lisp` from disk to change current game state variables

 Generate behavior model menu:
```
 Training data file path:
 <input-box>

 Output file path:
 <input-box>

 > Run training
```
 - `Submit` button will run the LightGBM training on given the "Training data file path" and outputs the `.model` file to be used for inference in games


 - Save by default in OS's home directory `~/pea-soup-save-data`
    - Each new game creates a folder with that game's name (i.e. game named "Untitled-game-67" will be in folder `~/pea-soup-save-data/Untitled-game-67`)
    - Inside of that folder is the `config.data.lisp` file for that game, and the `pea-soup-map` file for that game

 - Create ego-centric neighborhood dump centered on any given entity
    - Should contain enough information to allow a movement, healing, or attack decision in the 4 directions to be made
    - Must only contain limited, discrete categories for each setting
    - Search in a 4 20x20 squares in all 4 directions
       - Cache findings temporarily in 4 buckets so that overlapping squares are not reiterated, only the untouched parts are
       - Use a pathfind to get if any entity in a direction square is reachable (short circuit if any are and mark that direction as having a navigatable entity)
    - Record all things in a 7x7 grid around self
    - Context schema:
       - 4x direction square entity navigability status (can be `true`, `false`)
       - 4x direction square entity composition (can be `no_entity`, `only_ally`, `only_enemy`, `both_ally_enemy`)
       - 1x self health buckets (`0-33`, `33-67`, `67-100`, `100`)
       - 1x self prev action choice (`move_up`, `move_down`, `move_left`, `move_right`, `attack_up`, `attack_down`, `attack_left`, `attack_right`, `heal_up`, `heal_down`, `heal_left`, `heal_right`)
       - 49x surrounding tiles (`.`, `#`, `A`, `S`, `E`, `R`)
          - `.` -> floor
          - `#` -> wall
          - `A` -> ally entity
          - `S` -> damaged ally entity
          - `E` -> enemy entity
          - `R` -> damaged enemy entity
 - Mount the ego-centric neighborhood dump onto the player to collect context+decision pairs whenever the player moves, heals, or attacks
    - Make each session output a different .json file (each json object instance is a "context" and "decision" object pair)
    - Output the .json files into a directory `training_dumps`
 - Add training mechanism for the .json dumps into a gradient boosted decision tree .onnx model and replace the temporary deterministic entity AIs with a blackbox model decision
    - Togglable training capture conditions:
       - Only when wall is visible in own 5x5 grid
       - Only when player is at specific damage level
       - Only when own teammates are in own 5x5 grid
       ...
 - Add config for spawning groups of entities with specific AI .onnx models or the default one
    - Config file only
# Sprint 4
 - Checksum verification of build pipeline dependency downloads
 - API versions for each trained model
    - Running a model trained on an old game API version will trigger a warning
    - All context fields for each version should have a default incase the current game version doesn't set them (for reverse compatibility)
 - Draw final Pea Soup art
    - Bowl of peas in a soup
    - Maybe make the peas anthropomorphic ?
 - Finishing touches
    - Smooth out any building/packaging issues
