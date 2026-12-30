# First Application - VCL

The finished program of the guide
[First Application](https://bero.github.io/BoldForDelphi/getting-started/first-app/): persons and the buildings they
own, stored in SQLite. If a step of the guide does not work in your own project, compare it with this one.

It is a VCL program, so it runs on Windows.

![The program: a grid with two persons, and below it a grid with the two buildings of the selected person](../../../docs/images/first-application.png)

## Running it

1. Open `FirstApplication.dproj` in Delphi and press **F9**. The search path of the project points to Bold's `Source`
   folder in this repository, so leave the example where it is.
2. The first time, click **Create DB**. The database is `building.db`, next to the program.
3. Click **Open system**.
4. Add persons with the upper navigator, and type in the grid.
5. Select a person and add buildings with the lower navigator. They belong to that person: select another person, and
   the lower grid changes.
6. Click **Update DB** to save.
7. Close the program. If there are unsaved changes, it asks whether to save them.

## What to compare

| File | Steps of the guide | What is in it |
|------|--------------------|---------------|
| `MainDataModule` | 2 to 5 | The Bold components, the database connection and the model |
| `BusinessClasses` | 5 and 6 | The classes that Bold generated from the model |
| `uMain` | 7 | The form with two list handles, two grids, two navigators and three actions, and the event handler that asks to save when the program closes |
| `FirstApplication.bld` | 5 | The model as a file |

To compare a form or data module with yours, right-click it in Delphi and choose **View as Text**. The two list
handles are the heart of the form:

| Handle | `RootHandle` | `Expression` |
|--------|--------------|--------------|
| `blhAllPersons` | `DataModule1.BoldSystemHandle1` | `Person.allInstances` |
| `blhOwnedBuildings` | `blhAllPersons` | `ownedBuildings` |

## Differences from the guide

- The guide sets a full path to the database in the Object Inspector. Here `Params.Database` holds only a file name,
  and `DataModuleCreate` adds the program's folder, so that the example runs from any folder.
- The names of the project, the main form's unit and the `.bld` file are free to choose.
