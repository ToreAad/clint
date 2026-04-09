# When a task is complete
- Run `task test` to verify the FiveAM suite.
- If entrypoint behavior changed, also exercise `task run` or `task dev` as appropriate.
- If packaging changed, run `task build` and confirm `clint.exe` is produced.
- Keep docs (`README.md`, contributor guidance) aligned with workflow changes.
- Since this workspace snapshot may not include `.git`, do not assume git metadata is available during automation.