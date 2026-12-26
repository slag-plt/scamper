-- A database of main at ea957f01, the last before projects, for migrate-projects.test.ts.
-- Its server made it: three accounts, files that are edited live, and one that Ada
-- shares with Grace. Sessions are left out.
--
/*M!999999\- enable the sandbox mode */ 
-- MariaDB dump 10.20-11.8.10-MariaDB, for debian-linux-gnu (x86_64)
--
-- Host: localhost    Database: scamper_main
-- ------------------------------------------------------
-- Server version	11.8.10-MariaDB-ubu2404

/*!40101 SET @OLD_CHARACTER_SET_CLIENT=@@CHARACTER_SET_CLIENT */;
/*!40101 SET @OLD_CHARACTER_SET_RESULTS=@@CHARACTER_SET_RESULTS */;
/*!40101 SET @OLD_COLLATION_CONNECTION=@@COLLATION_CONNECTION */;
/*!40101 SET NAMES utf8mb4 */;
/*!40103 SET @OLD_TIME_ZONE=@@TIME_ZONE */;
/*!40103 SET TIME_ZONE='+00:00' */;
/*!40014 SET @OLD_UNIQUE_CHECKS=@@UNIQUE_CHECKS, UNIQUE_CHECKS=0 */;
/*!40014 SET @OLD_FOREIGN_KEY_CHECKS=@@FOREIGN_KEY_CHECKS, FOREIGN_KEY_CHECKS=0 */;
/*!40101 SET @OLD_SQL_MODE=@@SQL_MODE, SQL_MODE='NO_AUTO_VALUE_ON_ZERO' */;
/*M!100616 SET @OLD_NOTE_VERBOSITY=@@NOTE_VERBOSITY, NOTE_VERBOSITY=0 */;

--
-- Table structure for table `account`
--

DROP TABLE IF EXISTS `account`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `account` (
  `id` varchar(36) NOT NULL,
  `accountId` text NOT NULL,
  `providerId` text NOT NULL,
  `userId` varchar(36) NOT NULL,
  `accessToken` text DEFAULT NULL,
  `refreshToken` text DEFAULT NULL,
  `idToken` text DEFAULT NULL,
  `accessTokenExpiresAt` timestamp(3) NULL DEFAULT NULL,
  `refreshTokenExpiresAt` timestamp(3) NULL DEFAULT NULL,
  `scope` text DEFAULT NULL,
  `password` text DEFAULT NULL,
  `createdAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  `updatedAt` timestamp(3) NOT NULL,
  PRIMARY KEY (`id`),
  KEY `account_userId_idx` (`userId`),
  CONSTRAINT `account_ibfk_1` FOREIGN KEY (`userId`) REFERENCES `user` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `account`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `account` WRITE;
/*!40000 ALTER TABLE `account` DISABLE KEYS */;
INSERT INTO `account` VALUES
('2CYmoz07vEWRHnl8XtTmoRCKYcoE5TLQ','9IT20UXhlkOEd1DOQQB2uVfXF5A8nLrd','credential','9IT20UXhlkOEd1DOQQB2uVfXF5A8nLrd',NULL,NULL,NULL,NULL,NULL,NULL,'ee28b82bd99b084aadf87eda79468173:8900a8c87fb440197290d110bcc59abe4b1872ee4a5e85976fae22bde5b35693edbf45c5001597eef3685ea039833834670242efda06a1bdb6ad78459d2ea2a0','2026-12-26 07:24:06.189','2026-12-26 07:24:06.189'),
('7UlsDtZEE80NQNKpLCaWzRxjFE9OLEwn','7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m','credential','7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m',NULL,NULL,NULL,NULL,NULL,NULL,'3b903c28a4ad6d0d84e8accaa1a42905:57ce59788664d8a7c15a447e2ac468f3ebfa070a95a05b08c15d1d8ff1e291da27a1c640fda21f7efb66d15bd8d591deaef6ad79f1861ee270b14a143b2a0f5c','2026-12-26 07:24:05.568','2026-12-26 07:24:05.568'),
('QvYa1oSQqtIOF7vK1bNcPNB4SP03K47C','UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','credential','UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf',NULL,NULL,NULL,NULL,NULL,NULL,'5443394dccdba30f14b3ea58d4e2d797:2f7f99a196474898485f0e98e83c1cdbd224d0230e13dd0f85940f129d161b64bbffebebeaa82a034053e37040af4fb59ef77069b41cfb21f4636210a58e4bfa','2026-12-26 07:24:04.943','2026-12-26 07:24:04.943');
/*!40000 ALTER TABLE `account` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `documents`
--

DROP TABLE IF EXISTS `documents`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `documents` (
  `file_id` bigint(20) unsigned NOT NULL,
  `doc_id` char(36) CHARACTER SET utf8mb4 COLLATE utf8mb4_nopad_bin NOT NULL,
  `state` longblob NOT NULL,
  `stored_at` datetime(3) NOT NULL,
  PRIMARY KEY (`file_id`),
  UNIQUE KEY `uniq_doc` (`doc_id`),
  CONSTRAINT `fk_doc_file` FOREIGN KEY (`file_id`) REFERENCES `files` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `documents`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `documents` WRITE;
/*!40000 ALTER TABLE `documents` DISABLE KEYS */;
INSERT INTO `documents` VALUES
(2,'9b557692-966e-4494-a64c-3e6b25c3b9b7',0x010197939EE00600040108636F6E74656E74730F28696D706F727420696D616765290A00,'2026-12-26 07:24:06.533'),
(3,'7dea6cb9-826f-40e7-96f1-2c6b6ac5c670',0x0101AC9B9EF00300040108636F6E74656E747314CEBB2C20E4B896E7958C20616E6420F09F8EA80A00,'2026-12-26 07:24:06.543');
/*!40000 ALTER TABLE `documents` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `file_links`
--

DROP TABLE IF EXISTS `file_links`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `file_links` (
  `file_id` bigint(20) unsigned NOT NULL,
  `access` enum('edit','view') NOT NULL,
  `token` char(22) CHARACTER SET utf8mb4 COLLATE utf8mb4_nopad_bin NOT NULL,
  PRIMARY KEY (`file_id`,`access`),
  UNIQUE KEY `uniq_token` (`token`),
  CONSTRAINT `fk_link_file` FOREIGN KEY (`file_id`) REFERENCES `files` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `file_links`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `file_links` WRITE;
/*!40000 ALTER TABLE `file_links` DISABLE KEYS */;
INSERT INTO `file_links` VALUES
(3,'edit','28KgtJIZU3V3MThq8nAUvQ');
/*!40000 ALTER TABLE `file_links` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `file_members`
--

DROP TABLE IF EXISTS `file_members`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `file_members` (
  `file_id` bigint(20) unsigned NOT NULL,
  `user_id` varchar(36) NOT NULL,
  `access` enum('edit','view') NOT NULL,
  `joined_at` datetime(3) NOT NULL,
  PRIMARY KEY (`file_id`,`user_id`),
  KEY `fk_member_user` (`user_id`),
  CONSTRAINT `fk_member_file` FOREIGN KEY (`file_id`) REFERENCES `files` (`id`) ON DELETE CASCADE,
  CONSTRAINT `fk_member_user` FOREIGN KEY (`user_id`) REFERENCES `user` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `file_members`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `file_members` WRITE;
/*!40000 ALTER TABLE `file_members` DISABLE KEYS */;
INSERT INTO `file_members` VALUES
(3,'7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m','edit','2026-12-26 07:24:06.661');
/*!40000 ALTER TABLE `file_members` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `files`
--

DROP TABLE IF EXISTS `files`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `files` (
  `id` bigint(20) unsigned NOT NULL AUTO_INCREMENT,
  `user_id` varchar(36) NOT NULL,
  `name` varchar(255) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
  `contents` longblob NOT NULL,
  `updated_at` datetime(3) NOT NULL,
  PRIMARY KEY (`id`),
  UNIQUE KEY `uniq_user_name` (`user_id`,`name`),
  CONSTRAINT `fk_file_user` FOREIGN KEY (`user_id`) REFERENCES `user` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=6 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `files`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `files` WRITE;
/*!40000 ALTER TABLE `files` DISABLE KEYS */;
INSERT INTO `files` VALUES
(1,'7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m','lab.scm',0x28646973706C617920226F6620477261636522290A,'2026-12-26 07:24:06.315'),
(2,'UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','lab.scm',0x28696D706F727420696D616765290A,'2026-12-26 07:24:06.433'),
(3,'UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','labs/partners.scm',0xCEBB2C20E4B896E7958C20616E6420F09F8EA80A,'2026-12-26 07:24:06.470'),
(4,'UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','picture.png',0x89504E470D0A1A0A0000000D49484452,'2026-12-26 07:24:06.478');
/*!40000 ALTER TABLE `files` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `histories`
--

DROP TABLE IF EXISTS `histories`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `histories` (
  `id` bigint(20) unsigned NOT NULL AUTO_INCREMENT,
  `user_id` varchar(36) NOT NULL,
  `filename` varchar(255) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL,
  `deleted_at` datetime(3) DEFAULT NULL,
  PRIMARY KEY (`id`),
  UNIQUE KEY `uniq_user_file` (`user_id`,`filename`),
  CONSTRAINT `fk_hist_user` FOREIGN KEY (`user_id`) REFERENCES `user` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=4 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `histories`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `histories` WRITE;
/*!40000 ALTER TABLE `histories` DISABLE KEYS */;
INSERT INTO `histories` VALUES
(1,'7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m','lab.scm',NULL),
(2,'UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','lab.scm',NULL),
(3,'UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','gone.scm','2026-12-26 07:24:06.521');
/*!40000 ALTER TABLE `histories` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `session`
--

DROP TABLE IF EXISTS `session`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `session` (
  `id` varchar(36) NOT NULL,
  `expiresAt` timestamp(3) NOT NULL,
  `token` varchar(255) NOT NULL,
  `createdAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  `updatedAt` timestamp(3) NOT NULL,
  `ipAddress` text DEFAULT NULL,
  `userAgent` text DEFAULT NULL,
  `userId` varchar(36) NOT NULL,
  PRIMARY KEY (`id`),
  UNIQUE KEY `token` (`token`),
  KEY `session_userId_idx` (`userId`),
  CONSTRAINT `session_ibfk_1` FOREIGN KEY (`userId`) REFERENCES `user` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `snapshots`
--

DROP TABLE IF EXISTS `snapshots`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `snapshots` (
  `id` bigint(20) unsigned NOT NULL AUTO_INCREMENT,
  `history_id` bigint(20) unsigned NOT NULL,
  `taken_at` datetime(3) NOT NULL,
  `contents` longtext NOT NULL,
  PRIMARY KEY (`id`),
  KEY `idx_hist_time` (`history_id`,`taken_at` DESC,`id` DESC),
  CONSTRAINT `fk_snap_hist` FOREIGN KEY (`history_id`) REFERENCES `histories` (`id`) ON DELETE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=4 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `snapshots`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `snapshots` WRITE;
/*!40000 ALTER TABLE `snapshots` DISABLE KEYS */;
INSERT INTO `snapshots` VALUES
(1,1,'2026-12-26 07:24:06.341','(display \"of Grace\")\n'),
(2,2,'2026-12-26 07:24:06.459','(import image)\n'),
(3,3,'2026-12-26 07:24:06.511','gone');
/*!40000 ALTER TABLE `snapshots` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `user`
--

DROP TABLE IF EXISTS `user`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `user` (
  `id` varchar(36) NOT NULL,
  `name` varchar(255) NOT NULL,
  `email` varchar(255) NOT NULL,
  `emailVerified` tinyint(1) NOT NULL,
  `image` text DEFAULT NULL,
  `createdAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  `updatedAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  PRIMARY KEY (`id`),
  UNIQUE KEY `email` (`email`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `user`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `user` WRITE;
/*!40000 ALTER TABLE `user` DISABLE KEYS */;
INSERT INTO `user` VALUES
('7TENbw5LV3FQOAzmCkFf7QE0pwvK7V7m','Grace','grace@example.edu',1,NULL,'2026-12-26 07:24:05.493','2026-12-26 07:24:05.493'),
('9IT20UXhlkOEd1DOQQB2uVfXF5A8nLrd','Alan','alan@example.edu',1,NULL,'2026-12-26 07:24:06.118','2026-12-26 07:24:06.118'),
('UWUAfvOJhQyxpQlsutuNrduLjqs9KsAf','Ada','ada@example.edu',1,NULL,'2026-12-26 07:24:04.868','2026-12-26 07:24:04.868');
/*!40000 ALTER TABLE `user` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;

--
-- Table structure for table `verification`
--

DROP TABLE IF EXISTS `verification`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!40101 SET character_set_client = utf8mb4 */;
CREATE TABLE `verification` (
  `id` varchar(36) NOT NULL,
  `identifier` varchar(255) NOT NULL,
  `value` text NOT NULL,
  `expiresAt` timestamp(3) NOT NULL,
  `createdAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  `updatedAt` timestamp(3) NOT NULL DEFAULT current_timestamp(3),
  PRIMARY KEY (`id`),
  KEY `verification_identifier_idx` (`identifier`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_uca1400_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Dumping data for table `verification`
--

SET @OLD_AUTOCOMMIT=@@AUTOCOMMIT, @@AUTOCOMMIT=0;
LOCK TABLES `verification` WRITE;
/*!40000 ALTER TABLE `verification` DISABLE KEYS */;
/*!40000 ALTER TABLE `verification` ENABLE KEYS */;
UNLOCK TABLES;
COMMIT;
SET AUTOCOMMIT=@OLD_AUTOCOMMIT;
/*!40103 SET TIME_ZONE=@OLD_TIME_ZONE */;

/*!40101 SET SQL_MODE=@OLD_SQL_MODE */;
/*!40014 SET FOREIGN_KEY_CHECKS=@OLD_FOREIGN_KEY_CHECKS */;
/*!40014 SET UNIQUE_CHECKS=@OLD_UNIQUE_CHECKS */;
/*!40101 SET CHARACTER_SET_CLIENT=@OLD_CHARACTER_SET_CLIENT */;
/*!40101 SET CHARACTER_SET_RESULTS=@OLD_CHARACTER_SET_RESULTS */;
/*!40101 SET COLLATION_CONNECTION=@OLD_COLLATION_CONNECTION */;
/*M!100616 SET NOTE_VERBOSITY=@OLD_NOTE_VERBOSITY */;

-- Dump completed on 2026-12-26  7:24:06
