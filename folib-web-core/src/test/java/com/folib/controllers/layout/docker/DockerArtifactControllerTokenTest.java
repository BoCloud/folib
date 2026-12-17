/*
 * Folib - [新一代AI制品仓库]
 * Copyright (C) 2025 bocloud.com.cn <folib@beyondcent.com>
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * 本程序是自由软件：您可依据GNU通用公共许可证（GPL-3.0+）条款重新发布和修改，
 * 但禁止任何形式的商业售卖行为（包括但不限于：直接销售、捆绑销售、云服务商用）。
 *
 * This program is distributed WITHOUT ANY WARRANTY.
 * Commercial sale of this software is expressly prohibited.
 *
 * For license details, see: https://www.gnu.org/licenses/gpl-3.0.html
 * 商业授权咨询请联系：folib@beyondcent.com
 */
package com.folib.controllers.layout.docker;

import com.folib.domain.User;
import com.folib.users.security.SecurityTokenProvider;
import com.folib.users.service.UserService;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.jose4j.jwt.JwtClaims;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests for the OAuth2 part of the Docker Registry V2 token endpoint.
 * <p>
 * The artifact promotion process pushes images with jib, which posts
 * {@code grant_type=refresh_token} to {@code /v2/token}. Without the OAuth2 handling the request was
 * answered with an anonymous token and the push was rejected with 401 Unauthorized.
 */
public class DockerArtifactControllerTokenTest {

    private static final Integer EXPIRE_SECONDS = 7200;

    private DockerArtifactController controller;

    private SecurityTokenProvider securityTokenProvider;

    private UserService userService;

    private AuthenticationManager authenticationManager;

    private HttpServletRequest request;

    private HttpServletResponse response;

    @BeforeEach
    public void setUp() {
        controller = new DockerArtifactController();
        securityTokenProvider = mock(SecurityTokenProvider.class);
        userService = mock(UserService.class);
        authenticationManager = mock(AuthenticationManager.class);
        request = mock(HttpServletRequest.class);
        response = mock(HttpServletResponse.class);
        ReflectionTestUtils.setField(controller, "securityTokenProvider", securityTokenProvider);
        ReflectionTestUtils.setField(controller, "userService", userService);
        ReflectionTestUtils.setField(controller, "authenticationManager", authenticationManager);
    }

    @Test
    public void refreshTokenGrantIssuesTokenForTokenOwner() throws Exception {
        User admin = mock(User.class);
        when(admin.isEnabled()).thenReturn(Boolean.TRUE);
        when(securityTokenProvider.getClaims(eq("refresh-token"), eq(true))).thenReturn(claimsWithSubject("admin"));
        when(userService.findByUsername("admin")).thenReturn(admin);
        when(userService.generateSecurityToken("admin", EXPIRE_SECONDS)).thenReturn("issued-token");

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "refresh_token", "refresh-token",
                null, null, "repository:foo:pull,push");

        assertEquals(HttpStatus.OK, entity.getStatusCode());
        Map<String, Object> body = (Map<String, Object>) entity.getBody();
        assertNotNull(body);
        assertEquals("issued-token", body.get("access_token"));
        assertEquals("issued-token", body.get("token"));
        assertEquals("Bearer", body.get("token_type"));
        assertEquals(EXPIRE_SECONDS, body.get("expires_in"));
        assertEquals("repository:foo:pull,push", body.get("scope"));
    }

    @Test
    public void refreshTokenGrantRejectsInvalidToken() {
        when(securityTokenProvider.getClaims(eq("broken-token"), eq(true)))
                .thenThrow(new RuntimeException("Invalid JWT"));

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "refresh_token", "broken-token",
                null, null, null);

        assertEquals(HttpStatus.UNAUTHORIZED, entity.getStatusCode());
    }

    @Test
    public void refreshTokenGrantRejectsAnonymousSubject() {
        when(securityTokenProvider.getClaims(eq("anonymous-token"), eq(true)))
                .thenReturn(claimsWithSubject("anonymousUser"));

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "refresh_token", "anonymous-token",
                null, null, null);

        assertEquals(HttpStatus.UNAUTHORIZED, entity.getStatusCode());
    }

    @Test
    public void refreshTokenGrantRejectsUnknownUser() {
        when(securityTokenProvider.getClaims(eq("refresh-token"), eq(true))).thenReturn(claimsWithSubject("ghost"));
        when(userService.findByUsername("ghost")).thenReturn(null);

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "refresh_token", "refresh-token",
                null, null, null);

        assertEquals(HttpStatus.UNAUTHORIZED, entity.getStatusCode());
    }

    @Test
    public void unsupportedGrantTypeIsRejected() {
        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "client_credentials", null,
                null, null, null);

        assertEquals(HttpStatus.BAD_REQUEST, entity.getStatusCode());
    }

    @Test
    public void passwordGrantIssuesTokenForValidCredentials() throws Exception {
        when(userService.generateSecurityToken("admin", EXPIRE_SECONDS)).thenReturn("issued-token");

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "password", null, "admin",
                "secret", null);

        assertEquals(HttpStatus.OK, entity.getStatusCode());
        Map<String, Object> body = (Map<String, Object>) entity.getBody();
        assertNotNull(body);
        assertEquals("issued-token", body.get("access_token"));
    }

    @Test
    public void passwordGrantRejectsInvalidCredentials() {
        when(authenticationManager.authenticate(any())).thenThrow(new RuntimeException("Bad credentials"));

        ResponseEntity<Object> entity = controller.oauth2Token(request, response, "password", null, "admin",
                "wrong", null);

        assertEquals(HttpStatus.UNAUTHORIZED, entity.getStatusCode());
    }

    private JwtClaims claimsWithSubject(String subject) {
        JwtClaims claims = new JwtClaims();
        claims.setSubject(subject);
        return claims;
    }
}
