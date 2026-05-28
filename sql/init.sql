-- ============================================================================
-- StatsGIS Database Initialization Script
-- PostgreSQL + PostGIS
-- ============================================================================
-- Run this file to set up the database:
--   psql -U postgres -d statsgis -f sql/init.sql
-- ============================================================================

-- Enable required extensions
CREATE EXTENSION IF NOT EXISTS postgis;
CREATE EXTENSION IF NOT EXISTS postgis_raster;
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";

-- ============================================================================
-- 1. USERS TABLE
-- ============================================================================
CREATE TABLE IF NOT EXISTS users (
    id            SERIAL PRIMARY KEY,
    username      VARCHAR(50) UNIQUE NOT NULL,
    password_hash VARCHAR(255) NOT NULL,
    email         VARCHAR(100),
    role          VARCHAR(20) DEFAULT 'user',
    is_active     BOOLEAN DEFAULT TRUE,
    created_at    TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
    last_login    TIMESTAMP
);

-- ============================================================================
-- 2. LAYERS TABLE (metadata for both vector and raster layers)
-- ============================================================================
CREATE TABLE IF NOT EXISTS layers (
    id              SERIAL PRIMARY KEY,
    name            VARCHAR(100) NOT NULL,
    description     TEXT DEFAULT '',
    layer_type      VARCHAR(20) NOT NULL CHECK (layer_type IN ('vector', 'raster')),
    geometry_type   VARCHAR(50) DEFAULT 'Unknown',
    source          VARCHAR(255) DEFAULT '',
    db_table_name   VARCHAR(100),           -- PostGIS table name for vector data
    raster_path     TEXT DEFAULT '',         -- File path for raster data
    srid            INTEGER DEFAULT 4326,
    owner_id        INTEGER REFERENCES users(id) ON DELETE CASCADE,
    is_public       BOOLEAN DEFAULT FALSE,
    style           JSONB DEFAULT '{}',
    created_at      TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
    updated_at      TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
    is_active       BOOLEAN DEFAULT TRUE
);

-- ============================================================================
-- 3. ANALYSIS RECORDS TABLE
-- ============================================================================
CREATE TABLE IF NOT EXISTS analysis_records (
    id              SERIAL PRIMARY KEY,
    user_id         INTEGER REFERENCES users(id) ON DELETE CASCADE,
    analysis_type   VARCHAR(50) NOT NULL,    -- 'regression', 'moran', 'kriging'
    layer_id        INTEGER REFERENCES layers(id) ON DELETE CASCADE,
    params          JSONB DEFAULT '{}',
    result_summary  JSONB DEFAULT '{}',
    created_at      TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);

-- ============================================================================
-- 4. DEFAULT ADMIN USER (password: admin123)
--    SHA-256 hash is pre-computed.
--    In production, change this immediately after first login.
-- ============================================================================
INSERT INTO users (username, password_hash, email, role)
VALUES ('admin', '240be518fabd2724ddb6f04eeb1da5967448d7e831c08c8fa822809f74c720a9',
        'admin@statsgis.local', 'admin')
ON CONFLICT (username) DO NOTHING;

-- ============================================================================
-- 5. SAMPLE LAYER: Yiyang City (Hunan, China) boundary placeholder
--    After downloading data from OpenStreetMap, import it:
--      shp2pgsql -s 4326 yiyang_boundary.shp public.yiyang_boundary | psql -d statsgis
--    Then register in layers table:
--      INSERT INTO layers (name, description, layer_type, geometry_type, db_table_name, srid, owner_id, is_public)
--      VALUES ('Yiyang Boundary', 'Yiyang city boundary from OSM', 'vector', 'Polygon', 'yiyang_boundary', 4326, 1, TRUE);
-- ============================================================================

-- ============================================================================
-- 6. INDEXES
-- ============================================================================
CREATE INDEX IF NOT EXISTS idx_layers_owner ON layers(owner_id);
CREATE INDEX IF NOT EXISTS idx_layers_active ON layers(is_active);
CREATE INDEX IF NOT EXISTS idx_layers_type ON layers(layer_type);
CREATE INDEX IF NOT EXISTS idx_analysis_user ON analysis_records(user_id);
CREATE INDEX IF NOT EXISTS idx_analysis_type ON analysis_records(analysis_type);

-- ============================================================================
-- 7. USAGE NOTES (displayed as a sample SQL block)
-- ============================================================================
-- After init, verify:
--   SELECT postgis_version();
--   SELECT * FROM users;
-- ============================================================================
