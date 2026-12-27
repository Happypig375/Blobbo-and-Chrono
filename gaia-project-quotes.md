# Reject double quotes in Gaia project names

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-project-quotes) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-project-quotes?quick_pull=1&title=Reject+double+quotes+in+Gaia+project+names&body=Linux+accepts+double+quotes+in+file+names.+When+Gaia+passes+a+quoted+project+name+through+the+command+line%2C+the+generated+folder+can+differ+from+the+path+Gaia+saves+for+restart.%0A%0AReject+double+quotes+in+%2A%2ANew+Project%2A%2A+and+explain+the+restriction+beside+the+name+field.+Spaces+remain+valid.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0AOn+Linux%2C+choose+%2A%2AGame+%E2%86%92+New+Project%2A%2A%2C+select+%2A%2AImSim+Game%2A%2A+and+enter+%60Draft+%22Two%22%60.%0A%0ABefore+the+fix%2C+%2A%2ACreate%2A%2A+is+enabled.+The+template+creates+%60Draft+Two%60+while+Gaia+expects+a+folder+with+the+quotes.+With+the+fix%2C+Gaia+shows+a+warning+and+disables+%2A%2ACreate%2A%2A.+Remove+the+quotes+and+create+%60Draft+Two%60+successfully.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BQuoted+name+accepted%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fdraft-name.png%29+%7C+%21%5BInvalid+name+warning%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fdraft-after.png%29+%7C) · [All changes](README.md)

Linux accepts double quotes in file names. When Gaia passes a quoted project name through the command line, the generated folder can differ from the path Gaia saves for restart.

Reject double quotes in **New Project** and explain the restriction beside the name field. Spaces remain valid.

### Reproduce in Gaia

On Linux, choose **Game → New Project**, select **ImSim Game** and enter `Draft "Two"`.

Before the fix, **Create** is enabled. The template creates `Draft Two` while Gaia expects a folder with the quotes. With the fix, Gaia shows a warning and disables **Create**. Remove the quotes and create `Draft Two` successfully.

| Before | After |
|---|---|
| ![Quoted name accepted](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/draft-name.png) | ![Invalid name warning](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/draft-after.png) |

### Review notes

This change covers name validation. Handling failures in external commands is separate.

### Additional captures

**Spaces remain valid**

![Spaces remain valid](Linux/draft-valid.png)