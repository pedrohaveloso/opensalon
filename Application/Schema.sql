CREATE TYPE user_role AS ENUM ('customer', 'staff', 'admin');
CREATE TYPE service_status AS ENUM ('active', 'inactive', 'unavailable');
CREATE TYPE appointment_status AS ENUM ('pending', 'confirmed', 'cancelled');
CREATE TYPE appointment_service_status AS ENUM ('pending', 'in_progress', 'completed', 'cancelled', 'no_show');
CREATE TYPE appointment_notice AS ENUM ('request_received', 'appointment_confirmed', 'appointment_changed', 'appointment_cancelled', 'cancelled_by_customer');
CREATE TYPE password_link_purpose AS ENUM ('first_access', 'forgotten_password');

CREATE TABLE users (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    name TEXT NOT NULL,
    email TEXT DEFAULT NULL UNIQUE,
    phone TEXT NOT NULL,
    password_hash TEXT DEFAULT NULL,
    access_role user_role DEFAULT 'customer' NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    failed_login_attempts INT DEFAULT 0 NOT NULL,
    password_token_hash TEXT DEFAULT NULL UNIQUE,
    password_token_expires_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    session_version INT DEFAULT 1 NOT NULL,
    email_confirmed_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    email_token_hash TEXT DEFAULT NULL UNIQUE,
    email_token_expires_at TIMESTAMP WITH TIME ZONE DEFAULT NULL
);

CREATE TABLE salon_settings (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    salon_name TEXT NOT NULL,
    headline TEXT NOT NULL,
    description TEXT NOT NULL,
    phone TEXT DEFAULT '' NOT NULL,
    address TEXT DEFAULT '' NOT NULL,
    logo_url TEXT DEFAULT NULL,
    primary_color TEXT NOT NULL,
    accent_color TEXT NOT NULL,
    background_color TEXT NOT NULL,
    change_deadline_in_days INT DEFAULT 2 NOT NULL,
    is_current BOOLEAN DEFAULT true NOT NULL UNIQUE,
    favicon_url TEXT DEFAULT NULL
);

CREATE TABLE carousel_slides (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    image_url TEXT NOT NULL,
    description TEXT DEFAULT '' NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL
);

CREATE TABLE services (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    name TEXT NOT NULL,
    description TEXT DEFAULT '' NOT NULL,
    price_in_cents INT NOT NULL,
    duration_in_minutes INT NOT NULL,
    status service_status DEFAULT 'active' NOT NULL,
    quantity INT DEFAULT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL
);

CREATE TABLE service_images (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    service_id UUID NOT NULL,
    image_url TEXT NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL
);

CREATE TABLE professionals (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    user_id UUID NOT NULL UNIQUE,
    is_active BOOLEAN DEFAULT true NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL
);

CREATE TABLE professional_services (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    professional_id UUID NOT NULL,
    service_id UUID NOT NULL,
    UNIQUE (professional_id, service_id)
);

CREATE TABLE business_hours (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    weekday INT NOT NULL UNIQUE,
    opens_at TIME NOT NULL,
    closes_at TIME NOT NULL
);

CREATE TABLE professional_schedules (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    professional_id UUID NOT NULL,
    weekday INT NOT NULL,
    opens_at TIME NOT NULL,
    closes_at TIME NOT NULL,
    UNIQUE (professional_id, weekday)
);

CREATE TABLE closures (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    professional_id UUID DEFAULT NULL,
    starts_at TIMESTAMP WITHOUT TIME ZONE NOT NULL,
    ends_at TIMESTAMP WITHOUT TIME ZONE NOT NULL,
    reason TEXT DEFAULT '' NOT NULL
);

CREATE TABLE appointments (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    customer_id UUID NOT NULL,
    status appointment_status DEFAULT 'pending' NOT NULL,
    starts_at TIMESTAMP WITHOUT TIME ZONE NOT NULL,
    notes TEXT DEFAULT '' NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL
);

CREATE TABLE appointment_services (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    appointment_id UUID NOT NULL,
    service_id UUID NOT NULL,
    professional_id UUID NOT NULL,
    status appointment_service_status DEFAULT 'pending' NOT NULL,
    starts_at TIMESTAMP WITHOUT TIME ZONE NOT NULL,
    ends_at TIMESTAMP WITHOUT TIME ZONE NOT NULL,
    price_in_cents INT NOT NULL,
    holds_quantity BOOLEAN DEFAULT false NOT NULL
);

CREATE TABLE appointment_mail_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    appointment_id UUID NOT NULL,
    notice appointment_notice NOT NULL
);

CREATE TABLE password_link_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    user_id UUID NOT NULL,
    purpose password_link_purpose NOT NULL
);

CREATE TABLE email_confirmation_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    user_id UUID NOT NULL
);

CREATE INDEX service_images_service_id_index ON service_images (service_id);
CREATE INDEX professional_services_service_id_index ON professional_services (service_id);
CREATE INDEX closures_professional_id_index ON closures (professional_id);
CREATE INDEX appointments_customer_id_index ON appointments (customer_id);
CREATE INDEX appointments_starts_at_index ON appointments (starts_at);
CREATE INDEX appointment_services_appointment_id_index ON appointment_services (appointment_id);
CREATE INDEX appointment_services_service_id_index ON appointment_services (service_id);
CREATE INDEX appointment_services_professional_id_starts_at_index ON appointment_services (professional_id, starts_at);

ALTER TABLE service_images ADD CONSTRAINT service_images_ref_service_id FOREIGN KEY (service_id) REFERENCES services (id) ON DELETE CASCADE;
ALTER TABLE professionals ADD CONSTRAINT professionals_ref_user_id FOREIGN KEY (user_id) REFERENCES users (id) ON DELETE NO ACTION;
ALTER TABLE professional_services ADD CONSTRAINT professional_services_ref_professional_id FOREIGN KEY (professional_id) REFERENCES professionals (id) ON DELETE CASCADE;
ALTER TABLE professional_services ADD CONSTRAINT professional_services_ref_service_id FOREIGN KEY (service_id) REFERENCES services (id) ON DELETE CASCADE;
ALTER TABLE professional_schedules ADD CONSTRAINT professional_schedules_ref_professional_id FOREIGN KEY (professional_id) REFERENCES professionals (id) ON DELETE CASCADE;
ALTER TABLE closures ADD CONSTRAINT closures_ref_professional_id FOREIGN KEY (professional_id) REFERENCES professionals (id) ON DELETE CASCADE;
ALTER TABLE appointments ADD CONSTRAINT appointments_ref_customer_id FOREIGN KEY (customer_id) REFERENCES users (id) ON DELETE NO ACTION;
ALTER TABLE appointment_services ADD CONSTRAINT appointment_services_ref_appointment_id FOREIGN KEY (appointment_id) REFERENCES appointments (id) ON DELETE CASCADE;
ALTER TABLE appointment_services ADD CONSTRAINT appointment_services_ref_service_id FOREIGN KEY (service_id) REFERENCES services (id) ON DELETE NO ACTION;
ALTER TABLE appointment_services ADD CONSTRAINT appointment_services_ref_professional_id FOREIGN KEY (professional_id) REFERENCES professionals (id) ON DELETE NO ACTION;
ALTER TABLE appointment_mail_jobs ADD CONSTRAINT appointment_mail_jobs_ref_appointment_id FOREIGN KEY (appointment_id) REFERENCES appointments (id) ON DELETE CASCADE;
ALTER TABLE password_link_jobs ADD CONSTRAINT password_link_jobs_ref_user_id FOREIGN KEY (user_id) REFERENCES users (id) ON DELETE CASCADE;
ALTER TABLE email_confirmation_jobs ADD CONSTRAINT email_confirmation_jobs_ref_user_id FOREIGN KEY (user_id) REFERENCES users (id) ON DELETE CASCADE;

ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_has_a_single_row CHECK (is_current);
ALTER TABLE services ADD CONSTRAINT services_price_is_not_negative CHECK (price_in_cents >= 0);
ALTER TABLE services ADD CONSTRAINT services_duration_is_positive CHECK (duration_in_minutes > 0);
ALTER TABLE services ADD CONSTRAINT services_quantity_is_not_negative CHECK (quantity >= 0);
ALTER TABLE business_hours ADD CONSTRAINT business_hours_closes_after_opening CHECK (closes_at > opens_at);
ALTER TABLE professional_schedules ADD CONSTRAINT professional_schedules_closes_after_opening CHECK (closes_at > opens_at);
ALTER TABLE closures ADD CONSTRAINT closures_ends_after_start CHECK (ends_at > starts_at);
ALTER TABLE appointment_services ADD CONSTRAINT appointment_services_ends_after_start CHECK (ends_at > starts_at);

ALTER TABLE users ADD CONSTRAINT users_name_length CHECK (char_length(name) <= 120);
ALTER TABLE users ADD CONSTRAINT users_email_length CHECK (char_length(email) <= 254);
ALTER TABLE users ADD CONSTRAINT users_phone_length CHECK (char_length(phone) <= 11);
ALTER TABLE users ADD CONSTRAINT users_password_token_hash_length CHECK (char_length(password_token_hash) <= 64);
ALTER TABLE users ADD CONSTRAINT users_email_token_hash_length CHECK (char_length(email_token_hash) <= 64);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_salon_name_length CHECK (char_length(salon_name) <= 80);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_headline_length CHECK (char_length(headline) <= 120);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_description_length CHECK (char_length(description) <= 300);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_phone_length CHECK (char_length(phone) <= 11);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_address_length CHECK (char_length(address) <= 200);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_primary_color_length CHECK (char_length(primary_color) <= 7);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_accent_color_length CHECK (char_length(accent_color) <= 7);
ALTER TABLE salon_settings ADD CONSTRAINT salon_settings_background_color_length CHECK (char_length(background_color) <= 7);
ALTER TABLE carousel_slides ADD CONSTRAINT carousel_slides_description_length CHECK (char_length(description) <= 200);
ALTER TABLE services ADD CONSTRAINT services_name_length CHECK (char_length(name) <= 120);
ALTER TABLE closures ADD CONSTRAINT closures_reason_length CHECK (char_length(reason) <= 200);
ALTER TABLE appointments ADD CONSTRAINT appointments_notes_length CHECK (char_length(notes) <= 500);
