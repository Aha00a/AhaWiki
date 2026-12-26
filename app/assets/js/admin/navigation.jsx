import React, {useEffect, useState} from "react";
import {useLocation, useNavigate} from "react-router-dom";
import {Badge, Divider, Group, NavLink, Paper, Skeleton, Stack, Text} from "@mantine/core";
import {fetchJson} from "./api.js";
import {screenAt, serverScreens, siteScreens, siteSeqAt} from "./screens.js";

/** A line of the navigation, filled while `isShown`. What else it is given is the NavLink's. */
function ScreenLink({screen, isShown, quiet, ...rest}) {
    const navigate = useNavigate();
    return (
        <NavLink href={screen.href} label={screen.label} leftSection={<i className={screen.iconClassName} aria-hidden="true"/>} active={isShown} variant={isShown ? "filled" : quiet} onClick={(event) => { event.preventDefault(); navigate(screen.href); }} {...rest}/>
    );
}

function SiteNavItem({site, pathname, currentSiteSeq, isAdmin}) {
    const siteSeq = String(site.seq);
    const isCurrentSite = siteSeq === String(currentSiteSeq);
    const isActiveSite = siteSeqAt(pathname) === siteSeq;

    return (
        <ScreenLink screen={{href: `/Admin/Site/${siteSeq}`, label: `${site.name} (#${siteSeq})`, iconClassName: "fas fa-globe-asia"}} isShown={isActiveSite} quiet="light" opened={isCurrentSite || isActiveSite}>
            {siteScreens(siteSeq).filter((screen) => isAdmin || !screen.forServerAdmin).map((screen) => (
                <ScreenLink key={screen.href} screen={screen} isShown={screenAt(pathname).href === screen.href} quiet="subtle"/>
            ))}
        </ScreenLink>
    );
}

export default function Navigation({me}) {
    const [siteLinks, setSiteLinks] = useState([]);
    const {pathname} = useLocation();

    useEffect(() => {
        if (!me?.loggedIn) return;
        let mounted = true;
        fetchJson("/api/Admin/Sites")
            .then((data) => { if (mounted) setSiteLinks(Array.isArray(data) ? data : []); })
            .catch((err) => console.error("[AdminUI] navigation:sites:error", err));
        return () => { mounted = false; };
    }, [me]);

    if (!me) {
        return (
            <Stack gap={8}>
                <Paper withBorder radius="md" p={8}>
                    <Skeleton height={12} mb={8} radius="sm"/>
                    {[1, 2, 3].map((i) => <Skeleton key={i} height={32} mb={4} radius="sm"/>)}
                </Paper>
            </Stack>
        );
    }

    const isAdmin = me?.isAdmin ?? false;
    const currentSiteSeq = me?.currentSiteSeq ?? "";

    return (
        <Stack gap={8}>
            {isAdmin && (
                <Paper withBorder radius="md" p={8}>
                    <Text size="xs" c="dimmed" fw={700} tt="uppercase" mb={6}>전체 관리</Text>
                    <Stack gap={4}>
                        {serverScreens.map((screen) => <ScreenLink key={screen.href} screen={screen} isShown={screenAt(pathname).href === screen.href} quiet="light"/>)}
                    </Stack>
                </Paper>
            )}
            <Paper withBorder radius="md" p={8}>
                <Group justify="space-between" mb={6}>
                    <Text size="xs" c="dimmed" fw={700} tt="uppercase">Sites</Text>
                    {isAdmin && <Badge color="indigo" variant="light" size="sm">{siteLinks.length}</Badge>}
                </Group>
                <Stack gap={2}>
                    {siteLinks.map((site) => (
                        <SiteNavItem key={`site-${site.seq}`} site={site} pathname={pathname} currentSiteSeq={currentSiteSeq} isAdmin={isAdmin}/>
                    ))}
                    {siteLinks.length === 0 && <Text size="sm" c="dimmed" px="sm" py={6}>등록된 Site 가 없습니다.</Text>}
                </Stack>
            </Paper>
            <Divider my={6} label="바로가기" labelPosition="center"/>
            <Paper withBorder radius="md" p={6}>
                <NavLink href="/" label="위키로 돌아가기" description="관리자 영역을 나가 메인 위키로 이동" leftSection={<i className="fas fa-arrow-left" aria-hidden="true"/>} rightSection={<i className="fas fa-external-link-alt" aria-hidden="true"/>} color="gray" variant="subtle"/>
            </Paper>
        </Stack>
    );
}
