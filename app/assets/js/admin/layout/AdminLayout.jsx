import React, {useEffect, useState} from "react";
import {Outlet, useLocation} from "react-router-dom";
import {ActionIcon, AppShell, Badge, Group, Stack, Text, Title, useComputedColorScheme, useMantineColorScheme} from "@mantine/core";
import Navigation from "../navigation.jsx";
import {AdminContext} from "../context/AdminContext.jsx";
import {fetchJson, logError} from "../api.js";
import {screenAt} from "../screens.js";

/**
 * The wiki's theme toggle, with the same icons: it switches the same setting (theme.js). The scheme
 * is "auto" while the page follows the system, so the icon goes by what is shown.
 */
function ThemeToggle() {
    const {toggleColorScheme} = useMantineColorScheme();
    const isDark = useComputedColorScheme("light") === "dark";
    return (
        <ActionIcon variant="subtle" color="gray" size="lg" aria-label="Toggle theme" title="Toggle theme" aria-pressed={isDark} onClick={toggleColorScheme}>
            <i className={`fas ${isDark ? "fa-moon" : "fa-sun"}`}/>
        </ActionIcon>
    );
}

export default function AdminLayout() {
    const [me, setMe] = useState(null);
    const {pathname} = useLocation();

    useEffect(() => {
        fetchJson("/api/me").then(setMe).catch((err) => {
            logError("app:me:error", err);
            setMe({loggedIn: false});
        });
    }, []);

    return (
        <AdminContext.Provider value={{me}}>
            <AppShell padding="md" navbar={{width: 240, breakpoint: "sm"}}>
                <AppShell.Navbar p="md" style={{overflowY: "auto"}}>
                    <Stack mb="md" gap={4}>
                        <Text fw={700} size="lg">AhaWiki Admin</Text>
                    </Stack>
                    <Navigation me={me}/>
                </AppShell.Navbar>
                <AppShell.Main>
                    <Stack gap="md">
                        <Group justify="space-between" align="center">
                            <Title order={2}>{screenAt(pathname).label}</Title>
                            <Group gap="xs">
                                <ThemeToggle/>
                                <Badge variant="light" color="indigo" size="lg">Live</Badge>
                            </Group>
                        </Group>
                        <Outlet/>
                    </Stack>
                </AppShell.Main>
            </AppShell>
        </AdminContext.Provider>
    );
}
