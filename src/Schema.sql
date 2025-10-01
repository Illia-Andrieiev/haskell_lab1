CREATE DATABASE DeptResources;
USE DeptResources;

CREATE TABLE authors (
id INT AUTO_INCREMENT PRIMARY KEY,
name VARCHAR(255) NOT NULL,
affiliation VARCHAR(255)
);


CREATE TABLE resource_types (
id INT AUTO_INCREMENT PRIMARY KEY,
name VARCHAR(255) NOT NULL
);


CREATE TABLE users (
id INT AUTO_INCREMENT PRIMARY KEY,
username VARCHAR(255) NOT NULL,
email VARCHAR(255) NOT NULL
);


CREATE TABLE resources (
id INT AUTO_INCREMENT PRIMARY KEY,
title VARCHAR(255) NOT NULL,
author_id INT,
annotation TEXT,
type_id INT,
purpose TEXT,
open_date DATE,
usage_term INT,
usage_conditions TEXT,
FOREIGN KEY (author_id) REFERENCES authors(id),
FOREIGN KEY (type_id) REFERENCES resource_types(id)
);


CREATE TABLE addresses (
id INT AUTO_INCREMENT PRIMARY KEY,
resource_id INT,
url VARCHAR(500),
FOREIGN KEY (resource_id) REFERENCES resources(id)
);


CREATE TABLE usage_stats (
id INT AUTO_INCREMENT PRIMARY KEY,
resource_id INT,
user_id INT,
last_access DATETIME,
access_count INT,
FOREIGN KEY (resource_id) REFERENCES resources(id),
FOREIGN KEY (user_id) REFERENCES users(id)
);


CREATE TABLE tags (
id INT AUTO_INCREMENT PRIMARY KEY,
name VARCHAR(255)
);


CREATE TABLE resource_tags (
resource_id INT,
tag_id INT,
FOREIGN KEY (resource_id) REFERENCES resources(id),
FOREIGN KEY (tag_id) REFERENCES tags(id)
);