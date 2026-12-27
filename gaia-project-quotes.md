# Reject double quotes in Gaia project names

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-project-quotes)

## Reproduce in Gaia

On Linux choose Game → New Project and enter Draft "Two". Gaia passes the name through a quoted command line and creates Draft Two, but its restart state points to a different folder with quotes. Reject double quotes before enabling Create. Remove the quotes and create Draft Two successfully. This patch only validates the name. Handling failed external commands is a separate concern.

**Quoted name accepted**

![Quoted name accepted](Linux/draft-name.png)

**Invalid name warning**

![Invalid name warning](Linux/draft-after.png)

**Spaces remain valid**

![Spaces remain valid](Linux/draft-valid.png)